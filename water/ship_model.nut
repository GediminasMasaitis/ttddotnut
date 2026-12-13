/*
 * ttddotnut - water/ship_model.nut
 * The ship side of route appraisal: which ships can carry a cargo, what each
 * of them is like, and the quote for a sea route sailed by one of them.
 *
 * A "design" is what is known about one ship model for one cargo:
 *   engine, capacity, top (top speed), speed (cruise speed, derated for
 *   breakdowns), price, running (yearly, wear included), load_days, rating
 *
 * Besides the core fields (see economy/econ.nut) a water quote may carry
 *   sail       tiles a ship sails one way, once the docks are known
 *   own_fleet  on quotes of existing lines: ships the line already has
 */

ShipModel <- {
	LOAD_RATE = 148,        /* cargo units a ship takes on per day */
	KEEP_DAYS = 120,        /* how long the facts about the ship models are trusted */
	designs = null,         /* cargo -> array of designs */
	designs_date = 0,
	pool = -1,              /* number of ship models on offer when the designs were listed */
	measured = null,        /* "engine:cargo" -> capacity as a real depot reports it */
	purse = 0,              /* Econ.budget() of purse_date */
	purse_date = -1,

	function setup() {
		designs = {};
		measured = {};
	}

	/* ---- the ship models ---- */

	function stale() {
		local today = AIDate.GetCurrentDate();
		if (today - designs_date > KEEP_DAYS) return true;
		return AIEngineList(AIVehicle.VT_WATER).Count() != pool;
	}

	/* Every ship model that can be bought now and carries the cargo. */
	function designsFor(cargo) {
		if (stale()) {
			designs = {};
			designs_date = AIDate.GetCurrentDate();
			pool = AIEngineList(AIVehicle.VT_WATER).Count();
		}
		if (cargo in designs) return designs[cargo];
		local found = [];
		local engines = AIEngineList(AIVehicle.VT_WATER);
		engines.Valuate(AIEngine.IsBuildable);
		engines.KeepValue(1);
		engines.Valuate(AIEngine.CanRefitCargo, cargo);
		engines.KeepValue(1);
		foreach (engine, _ in engines) {
			local design = describe(engine, cargo);
			if (design != null) found.append(design);
		}
		designs[cargo] <- found;
		return found;
	}

	function describe(engine, cargo) {
		local capacity = capacityOf(engine, cargo);
		local top = AIEngine.GetMaxSpeed(engine);
		local price = AIEngine.GetPrice(engine);
		if (capacity <= 0 || top <= 0 || price <= 0) return null;
		local speed = top;
		local running = AIEngine.GetRunningCost(engine);
		if (Rules.breakdowns > 0) {
			/* A ship that breaks down crawls; one that wears out has to be replaced. */
			speed = Util.greater(4, top * (100 + AIEngine.GetReliability(engine)) / 200);
			local life_years = AIEngine.GetMaxAge(engine) / 365;
			if (life_years >= 1) running += price / life_years;
		}
		return {
			engine = engine,
			capacity = capacity,
			top = top,
			speed = speed,
			price = price,
			running = running,
			load_days = Util.greater(1, Util.ceilDiv(capacity, LOAD_RATE)),
			rating = Econ.steadyRating(top)
		};
	}

	/*
	 * Units of the cargo one ship carries. A real depot gives the true figure
	 * after refitting; until the company has one, the catalogue figure stands in.
	 */
	function capacityOf(engine, cargo) {
		local slot = engine + ":" + cargo;
		if (slot in measured) return measured[slot];
		local depot = Harbour.anyDepot();
		if (depot != -1) {
			local real = AIVehicle.GetBuildWithRefitCapacity(depot, engine, cargo);
			if (real > 0) {
				measured[slot] <- real;
				return real;
			}
		}
		return AIEngine.GetCapacity(engine);
	}

	/* The first depot makes true capacities available: list the designs afresh. */
	function depotBuilt() {
		if (measured.len() == 0) designs = {};
	}

	/* ---- quotes ---- */

	/* What the company can spend on a new line; asked once a day at most. */
	function budget() {
		local today = AIDate.GetCurrentDate();
		if (today != purse_date) {
			purse = Econ.budget(0);
			purse_date = today;
		}
		return purse;
	}

	/* A quote for one design with nothing derived yet; resize() completes it. */
	function draft(design, cargo, distance, supply, two_way) {
		local q = Econ.blank("water", cargo, distance, supply < 10 ? 10 : supply, two_way);
		q.engine <- design.engine;
		q.capacity <- design.capacity;
		q.speed <- design.speed;
		q.rating <- design.rating;
		q.load_days <- design.load_days;
		q.price = design.price;
		q.running = design.running;
		return q;
	}

	/* Tiles sailed one way: the way found round the land, or the plain distance while no docks are known. */
	function sailOf(q) {
		return ("sail" in q) ? q.sail : q.distance;
	}

	/*
	 * Ships a route can take: one may leave each end every day and they should
	 * not sail closer than half a tile behind each other. Vehicle slots and,
	 * for a line that is still a plan, the money at hand limit it further.
	 */
	function fleetLimit(q) {
		local existing = "own_fleet" in q;
		local top = Util.lesser(2 * q.cruise_days + 1, 2 * (sailOf(q) + 4)) + 2;
		local room = Rules.slotsLeft(AIVehicle.VT_WATER) + (existing ? q.own_fleet : 0);
		if (top > room) top = room;
		if (!existing) {
			local affordable = budget() / q.price;
			if (top > affordable) top = affordable;
		}
		return top;
	}

	function buildCost(cargo) {
		local cost = Bank.priced(4000);
		if (Cargos.isTownMade(cargo) && Rules.distant_join) cost += Bank.priced(5000);
		return cost;
	}

	/*
	 * Derive everything that follows from the distances, the supply and the
	 * chain the route is part of, for the ship already chosen; then score it.
	 */
	function resize(q) {
		q.cruise_days <- Econ.travelDays(sailOf(q), q.speed);
		q.line_capacity <- 100 * q.capacity;
		q.fleet_max = Util.greater(1, fleetLimit(q));
		q.build_cost = buildCost(q.cargo);
		q.build_days = 125 + 2 * q.distance;
		Econ.sizeSimple(q);
		local dwell = (q.wait_days - q.load_days) / 2;
		if (dwell > 0) {
			/* Cargo taken on early grows old in the hold while the ship waits to fill up. */
			q.transit_extra += dwell;
			Econ.sizeSimple(q);
			q.transit_extra -= dwell;
		}
		return Econ.score(q);
	}

	/*
	 * The best ship for a flow, as a complete quote, or null when no ship pays.
	 * `context` holds fields to set before sizing (sail, pay_distance,
	 * transit_extra, cascade, onward_cost, own_fleet ...), or is null.
	 */
	function best(cargo, distance, supply, two_way, context) {
		local winner = null;
		foreach (design in designsFor(cargo)) {
			if (!AIEngine.IsBuildable(design.engine)) continue;
			local q = draft(design, cargo, distance, supply, two_way);
			if (context != null) {
				foreach (field, value in context) q[field] <- value;
			}
			q.cruise_days <- Econ.travelDays(sailOf(q), q.speed);
			if (fleetLimit(q) < 1) continue;
			resize(q);
			if (q.income < 0) continue;
			if (winner == null || q.value > winner.value) winner = q;
		}
		return winner;
	}
}
