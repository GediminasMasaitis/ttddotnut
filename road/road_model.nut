/*
 * ttddotnut - road/road_model.nut
 * The road vehicle model: which lorry or bus suits a cargo flow, how fast it
 * really goes when loaded, how many of them a line needs and can take, and
 * what the road will cost. The shared sizing and scoring is done by Econ.
 */

RoadModel <- {
	FREIGHT_PER_DAY = 18,  /* units a lorry loads in a day */
	TOWN_PER_DAY = 9,      /* passengers or mail bags loaded in a day */
	DEPOT_DAYS = 4,        /* time lost on a one-way trip to the depot call and the stop itself */
	LOADS_A_MONTH = 10,    /* what one stop lets a line move, in vehicle loads */
	FARM_SHARE = 40,       /* percent of new road assumed to cross fields */
	LIST_DAYS = 60,        /* how long an engine list is trusted */

	lists = null,          /* cargo -> { date, specs } */
	measured = null,       /* "engine:cargo" -> capacity as reported by a depot */

	function setup() {
		lists = {};
		measured = {};
	}

	function forget() {
		lists = {};
	}

	/* ---- the engines ---- */

	function usable(engine, cargo) {
		if (!AIEngine.IsBuildable(engine) || !AIEngine.CanRefitCargo(engine, cargo)) return false;
		if (AIRoad.GetRoadTramType(AIEngine.GetRoadType(engine)) != AIRoad.ROADTRAMTYPES_ROAD) return false;
		return AIEngine.HasPowerOnRoad(engine, RoadNet.road_type);
	}

	/* A depot to ask about refitted capacities, or -1 while the company has none. */
	function anyDepot() {
		local depots = AIDepotList(AITile.TRANSPORT_ROAD);
		return depots.Count() > 0 ? depots.Begin() : -1;
	}

	function capacityOf(engine, cargo) {
		if (AIEngine.GetCargoType(engine) == cargo) return AIEngine.GetCapacity(engine);
		local slot = engine + ":" + cargo;
		if (slot in measured) return measured[slot];
		local depot = anyDepot();
		if (depot == -1) return AIEngine.GetCapacity(engine);
		local capacity = AIVehicle.GetBuildWithRefitCapacity(depot, engine, cargo);
		if (capacity < 0) capacity = 0;
		measured[slot] <- capacity;
		return capacity;
	}

	/* Pull minus drag of a vehicle of `weight` tonnes at `speed` km/h on the flat. */
	function surplus(power, effort, weight, speed) {
		local pull = effort * 1000.0;
		local by_power = power * 746.0 / (speed * 5.0 / 18.0);
		if (by_power < pull) pull = by_power;
		return pull - weight * (75.0 * (128 + speed) / 128 + 10) - 30.0 * speed;
	}

	/* The speed a loaded vehicle settles at on level road. */
	function loadedSpeed(engine, weight) {
		local top = AIEngine.GetMaxSpeed(engine);
		local power = AIEngine.GetPower(engine);
		local effort = AIEngine.GetMaxTractiveEffort(engine);
		if (power <= 0 || effort <= 0) return top;
		local low = 0;
		local high = top;
		local speed = top;
		while (true) {
			speed = (low + high) / 2;
			if (high - low < 5 || speed <= 3) break;
			if (surplus(power, effort, weight, speed) > 0) low = speed;
			else high = speed;
		}
		return speed;
	}

	function cruiseSpeed(engine, cargo, capacity) {
		local weight = AIEngine.GetWeight(engine) + AICargo.GetWeight(cargo, capacity);
		local speed = loadedSpeed(engine, weight);
		if (Rules.breakdowns > 0) {
			speed = speed * (100 + AIEngine.GetReliability(engine)) / 200;
			if (speed < 4) speed = 4;
		}
		local limit = AIRoad.GetMaxSpeed(RoadNet.road_type) / 2;
		if (limit >= 1 && speed > limit) speed = limit;
		return speed < 1 ? 1 : speed;
	}

	/*
	 * What a vehicle costs a year: running cost and, where vehicles wear out
	 * (breakdowns on), the share of its price that its lifetime uses up.
	 */
	function yearlyCost(engine) {
		local cost = AIEngine.GetRunningCost(engine);
		local life = AIEngine.GetMaxAge(engine) / 365;
		if (Rules.breakdowns > 0 && life >= 1) cost += AIEngine.GetPrice(engine) / life;
		return cost;
	}

	function describeEngine(engine, cargo) {
		local capacity = capacityOf(engine, cargo);
		if (capacity <= 0) return null;
		local rate = Cargos.isTownMade(cargo) ? TOWN_PER_DAY : FREIGHT_PER_DAY;
		return {
			engine = engine,
			capacity = capacity,
			price = AIEngine.GetPrice(engine),
			running = yearlyCost(engine),
			speed = cruiseSpeed(engine, cargo, capacity),
			rating = Econ.steadyRating(AIEngine.GetMaxSpeed(engine)),
			load_days = Util.greater(1, Util.ceilDiv(capacity, rate))
		};
	}

	/* Every engine that can carry the cargo, with the figures that do not depend on the line. */
	function candidates(cargo) {
		local today = AIDate.GetCurrentDate();
		if (cargo in lists) {
			local known = lists[cargo];
			local fresh = today - known.date <= LIST_DAYS;
			foreach (spec in known.specs) {
				if (!AIEngine.IsBuildable(spec.engine)) fresh = false;
			}
			if (fresh) return known.specs;
		}
		local specs = [];
		foreach (engine, _ in AIEngineList(AIVehicle.VT_ROAD)) {
			if (!usable(engine, cargo)) continue;
			local spec = describeEngine(engine, cargo);
			if (spec != null) specs.append(spec);
		}
		lists[cargo] <- { date = today, specs = specs };
		return specs;
	}

	/* ---- the road ---- */

	function buildCost(cargo, distance) {
		local piece = AIRoad.GetBuildCost(RoadNet.road_type, AIRoad.BT_ROAD);
		local fields = Bank.priced(540) * FARM_SHARE / 100;
		local cost = (2 * piece + fields) * distance + Bank.priced(4000);
		if (Cargos.isTownMade(cargo)) cost += Bank.priced(5000);
		return cost;
	}

	/* Total length of the road lines the company runs. */
	function networkLength() {
		local total = 0;
		foreach (line in Lines.ofMode("road")) {
			if (line.quote != null && !line.gone()) total += line.quote.distance;
		}
		return total;
	}

	/* What `distance` more tiles of road add to the yearly bill. */
	function upkeep(distance) {
		local nominal = distance * 2 * AIRoad.GetMaintenanceCostFactor(RoadNet.road_type);
		if (!Rules.infra_upkeep) return nominal;
		local have = networkLength();
		if (have <= 0) return nominal;
		local yearly = AIInfrastructure.GetMonthlyRoadCosts(Bank.me, RoadNet.road_type) * 12;
		return (yearly * (pow((have + distance).tofloat() / have, 1.49) - 1)).tointeger();
	}

	/* ---- quotes ---- */

	/* Most vehicles the road between the stops takes: one every half tile, or as many as arrive a day apart. */
	function roadLimit(distance, speed) {
		local travel = distance * 664 / speed / 24;
		return Util.lesser(2 * travel + 1, (distance + 4) * 2) + 2;
	}

	/*
	 * Everything that follows from the distance for the engine already in the
	 * quote: travel time, how many vehicles fit, what the road costs. A plan
	 * may count on no more vehicles than there are free slots and money for;
	 * a line that exists (`built` in the quote) is held back only when it
	 * comes to buying. False when a plan is left without a single vehicle.
	 */
	function derive(q) {
		local distance = q.distance;
		q.cruise_days <- Econ.travelDays(distance, q.speed) + DEPOT_DAYS;
		q.upkeep = upkeep(distance);
		q.build_cost = buildCost(q.cargo, distance);
		q.build_days = 125 + 3 * distance;
		q.line_capacity <- LOADS_A_MONTH * q.capacity;
		q.fleet_max = roadLimit(distance, q.speed);
		if (!("built" in q)) {
			local means = Rules.slotsLeft(AIVehicle.VT_ROAD);
			if (q.price > 0) means = Util.lesser(means, Econ.budget(q.upkeep) / q.price);
			if (q.fleet_max > means) q.fleet_max = means;
			if (means < 1) return false;
		}
		Econ.sizeSimple(q);
		Econ.score(q);
		return true;
	}

	function resize(q) {
		if (derive(q)) return q.value;
		q.fleet_max = 1;
		Econ.sizeSimple(q);
		Econ.score(q);
		q.value = -1;
		return q.value;
	}

	/*
	 * The best design for the flow. `hints` may carry the chain context of a
	 * feeder (pay_distance, transit_extra, onward_cost, cascade, feeder) and
	 * `built` for a line that already runs.
	 */
	function quote(cargo, distance, supply, two_way, hints) {
		if (supply < 10) supply = 10;
		local keep_losers = "feeder" in hints && hints.feeder;
		local best = null;
		foreach (spec in candidates(cargo)) {
			local q = Econ.blank("road", cargo, distance, supply, two_way);
			foreach (field, value in spec) q[field] <- value;
			foreach (field, value in hints) q[field] <- value;
			if (!derive(q)) continue;
			if (q.income < 0 && !keep_losers) continue;
			if (best == null || q.value > best.value) best = q;
		}
		return best;
	}
}
