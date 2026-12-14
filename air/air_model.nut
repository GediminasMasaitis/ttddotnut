/*
 * ttddotnut - air/air_model.nut
 * The appraisal of an air service: which aircraft on which type of airport,
 * how long a flight takes, how many aircraft the airports can take and what
 * a round trip earns. Econ does the shared sizing and scoring.
 *
 * Fields an air quote carries besides the common ones:
 *   airport      airport type the design needs at both ends
 *   span         days between arrivals the airports allow this line
 *   flight       share of the Manhattan distance really flown, in thousandths
 *   mail_room    mail compartment of a passenger aircraft
 *   reliability  of the engine, percent
 *   existing     the line is built: no budget limit on its fleet
 *   own_fleet    aircraft the line already has (they hold vehicle slots)
 *   rated_speed  speed in the unit station ratings go by
 *   fills_both   aircraft wait for a full load at both ends, not only at the source
 */

AirModel <- {
	APPROACH = 30,         /* tiles' worth of flying spent on take-off, approach and landing */
	LOAD_RATE = 74,        /* units loaded a day; mail loads at half the rate */
	catalog = null,        /* cargo -> { date, list of aircraft facts } */

	function setup() {
		catalog = {};
	}

	/* ---- the aircraft on offer ---- */

	function forgetCatalog() {
		catalog = {};
	}

	/* A hangar of ours, to ask the game about refitted capacities; -1 when there is none yet. */
	function anyHangar() {
		foreach (line in Lines.ofMode("air")) {
			if (line.src_depot != -1 && AIAirport.IsHangarTile(line.src_depot)) return line.src_depot;
		}
		return -1;
	}

	/* Units of `cargo` an aircraft carries; guessed from the catalogue while no hangar exists. */
	function capacityOf(engine, cargo, hangar) {
		if (hangar != -1) {
			local real = AIVehicle.GetBuildWithRefitCapacity(hangar, engine, cargo);
			if (real > 0) return real;
		}
		local seats = AIEngine.GetCapacity(engine);
		if (cargo == AIEngine.GetCargoType(engine) || Cargos.isTownMade(cargo)) return seats;
		return seats / 2;
	}

	/* Mail a passenger aircraft takes along: read off one we own, else an eighth of the seats. */
	function mailRoomOf(engine, seats) {
		if (Cargos.mail == -1) return 0;
		local fleet = AIVehicleList();
		fleet.Valuate(AIVehicle.GetEngineType);
		fleet.KeepValue(engine);
		fleet.Valuate(AIVehicle.GetCapacity, Cargos.passengers);
		fleet.KeepAboveValue(0);
		if (!fleet.IsEmpty()) return AIVehicle.GetCapacity(fleet.Begin(), Cargos.mail);
		return seats / 8;
	}

	/* Aircraft that can carry the cargo, with the figures the appraisal needs. Refreshed monthly. */
	function aircraftFor(cargo) {
		if (cargo in catalog) {
			local known = catalog[cargo];
			if (AIDate.GetCurrentDate() - known.date < 30) return known.list;
		}
		local hangar = anyHangar();
		local engines = AIEngineList(AIVehicle.VT_AIR);
		engines.Valuate(AIEngine.CanRefitCargo, cargo);
		engines.KeepValue(1);
		local list = [];
		foreach (engine, _ in engines) {
			local plane = AIEngine.GetPlaneType(engine);
			if (plane == AIAirport.PT_HELICOPTER || !AIEngine.IsBuildable(engine)) continue;
			local capacity = capacityOf(engine, cargo, hangar);
			local speed = AIEngine.GetMaxSpeed(engine);
			if (capacity <= 0 || speed <= 0) continue;
			list.append({
				engine = engine,
				capacity = capacity,
				mail_room = cargo == Cargos.passengers ? mailRoomOf(engine, capacity) : 0,
				speed = speed,
				price = AIEngine.GetPrice(engine),
				running = yearlyCost(engine),
				reliability = Util.greater(AIEngine.GetReliability(engine), 10),
				big = plane == AIAirport.PT_BIG_PLANE,
				reach = AIEngine.GetMaximumOrderDistance(engine)
			});
		}
		catalog[cargo] <- { date = AIDate.GetCurrentDate(), list = list };
		return list;
	}

	/* Running cost plus, where aircraft wear out, the yearly share of the purchase price. */
	function yearlyCost(engine) {
		local cost = AIEngine.GetRunningCost(engine);
		if (Rules.breakdowns == 0) return cost;
		local years = AIEngine.GetMaxAge(engine) / 365;
		if (years < 1) return cost;
		return cost + AIEngine.GetPrice(engine) / years;
	}

	/* ---- time in the air ---- */

	/*
	 * Days to fly `tiles`. Where vehicles break down, an aircraft limps on at a
	 * fixed low speed after a breakdown; the longer the flight and the worse the
	 * reliability, the more of it is flown that way.
	 */
	function flightDays(tiles, speed, reliability) {
		local limp = 320 / Util.greater(1, Rules.read("vehicle.plane_speed", 4));
		local broken = 0.0;
		if (Rules.breakdowns > 0 && speed > limp) {
			local chance = tiles / (reliability * 1.5 * speed * 24 / 664);
			if (chance > 1) chance = 1.0;
			broken = chance * tiles / 2;
		}
		local days = (broken * 664 / limp / 24 + (tiles - broken) * 664 / speed / 24).tointeger();
		return days < 1 ? 1 : days;
	}

	function loadDays(cargo, capacity) {
		local rate = cargo == Cargos.mail ? LOAD_RATE / 2 : LOAD_RATE;
		return Util.greater(1, Util.ceilDiv(capacity, rate));
	}

	/* ---- the quote ---- */

	/* Most aircraft the line may have: airport traffic, free vehicle slots and, before building, money. */
	function fleetLimit(q, hop_days) {
		local most = 2 * hop_days / q.span + 1;
		local dense = 2 * (q.distance + 4);
		if (most > dense) most = dense;
		local limit = (most + 2).tointeger();
		local room = Rules.slotsLeft(AIVehicle.VT_AIR) + q.own_fleet;
		if (limit > room) limit = room;
		if (!q.existing && q.price > 0) {
			local affordable = Econ.budget(q.upkeep) / q.price;
			if (limit > affordable) limit = affordable;
		}
		return limit;
	}

	/* Both ends wait for a full load, so the aircraft earns a full load each way. */
	function fullBothWays(q) {
		local income = (2 * q.unit_income + q.cascade) * q.capacity;
		if (q.mail_room > 0) {
			local mail = AICargo.GetCargoIncome(Cargos.mail, q.pay_distance, q.cruise_days + q.transit_extra);
			income += 2 * mail * q.mail_room;
		}
		q.trip_income = income;
	}

	/* Everything that follows from the engine, the airport type, the distance and the supply. */
	function resize(q) {
		local path = q.distance * q.flight / 1000.0;
		q.cruise_days <- flightDays(path + APPROACH, q.speed, q.reliability);
		q.load_days <- loadDays(q.cargo, q.capacity);
		q.upkeep = Airports.yearlyUpkeep(q.airport);
		q.build_cost = Airports.pairCost(q.airport);
		if (Cargos.isTownMade(q.cargo) && Rules.distant_join && AirMode.loaded("TownReach")) q.build_cost += Bank.priced(5000);
		q.build_days = 300;
		local limit = fleetLimit(q, path * 664 / q.speed / 24);
		q.fleet_max = limit < 1 ? 1 : limit;
		q.line_capacity <- 30 * q.capacity / q.span;
		Econ.sizeSimple(q);
		q.fills_both <- q.two_way;
		if (q.two_way) fullBothWays(q);
		return Econ.score(q);
	}

	function design(fact, type, cargo, distance, supply, two_way, hints) {
		local q = Econ.blank("air", cargo, distance, supply, two_way);
		q.engine <- fact.engine;
		q.capacity <- fact.capacity;
		q.mail_room <- two_way ? fact.mail_room : 0;
		q.speed <- fact.speed;
		q.price = fact.price;
		q.running = fact.running;
		q.reliability <- fact.reliability;
		/* For the rating the game counts an aircraft's speed in its old unit, 12.8 km/h. */
		q.rated_speed <- fact.speed * Util.greater(1, Rules.read("vehicle.plane_speed", 4)) * 10 / 128;
		q.rating <- Econ.steadyRating(q.rated_speed);
		q.airport <- type;
		q.span <- Airports.kinds[type].span * (("sharers" in hints) ? hints.sharers : 1);
		q.flight <- ("flight" in hints) ? hints.flight : 1000;
		q.existing <- ("existing" in hints) && hints.existing;
		q.own_fleet <- ("own_fleet" in hints) ? hints.own_fleet : 0;
		return q;
	}

	/*
	 * The best aircraft and airport type for the flow. Hints understood:
	 *   types      airport types to choose from (default: all on offer)
	 *   sharers    lines sharing the busier airport, this one included
	 *   flight     see above; min_reach: order distance the aircraft must cover
	 *   existing, own_fleet   for a line that is already running
	 *   engine     consider this aircraft model only
	 */
	function quote(cargo, distance, supply, two_way, hints) {
		if ("feeder" in hints) return null;
		local types = ("types" in hints) ? hints.types : Airports.available();
		local min_reach = ("min_reach" in hints) ? hints.min_reach : distance * distance;
		local existing = ("existing" in hints) && hints.existing;
		if (!existing && Rules.slotsLeft(AIVehicle.VT_AIR) < 1) return null;
		local means = existing ? 0 : Econ.budget();
		local best = null;
		foreach (fact in aircraftFor(cargo)) {
			if (fact.reach > 0 && fact.reach <= min_reach) continue;
			if (!existing && fact.price > means) continue;
			if (("engine" in hints) && hints.engine != fact.engine) continue;
			foreach (type in types) {
				if (fact.big && !Airports.kinds[type].big) continue;
				local q = design(fact, type, cargo, distance, supply, two_way, hints);
				resize(q);
				if (q.income < 0 && !existing) continue;
				if (best == null || q.value > best.value) best = q;
			}
		}
		return best;
	}

	/* ---- fitting a quote to two places ---- */

	/* Replace the design in `q` by `other`, keeping what the planner set for the chain it is part of. */
	function adopt(q, other) {
		local kept = {};
		foreach (field in ["pay_distance", "transit_extra", "cascade", "onward_cost", "onward_fleet"]) kept[field] <- q[field];
		foreach (field, value in other) q[field] <- value;
		foreach (field, value in kept) q[field] = value;
	}

	/* The town whose middle is the tile, or -1. */
	function townAt(tile) {
		local town = AITile.GetClosestTown(tile);
		return AITown.GetLocation(town) == tile ? town : -1;
	}

	/* The supply of a quote, capped by what an airport at the edge of each town collects. */
	function withinReach(q, from_tile, to_tile) {
		if (!Cargos.isTownMade(q.cargo)) return q.supply;
		local amount = q.supply;
		local from = townAt(from_tile);
		if (from != -1) amount = Util.lesser(amount, Atlas.town(from).offer(q.cargo, "air") * Airports.townShare(from, q.airport) / 100);
		local to = q.two_way ? townAt(to_tile) : -1;
		if (to != -1) amount = Util.lesser(amount, Atlas.town(to).offer(q.cargo, "air") * Airports.townShare(to, q.airport) / 100);
		return Util.greater(1, amount);
	}

	/*
	 * Can the two places be linked by air with this design? Both need room for
	 * the airport type and the aircraft must have the range; if not, the best
	 * design that does fit takes its place. Also puts in the real flying distance.
	 */
	function suits(q, from_tile, to_tile) {
		local here = Airports.typesAt(from_tile, q.cargo);
		local types = [];
		foreach (type in Airports.typesAt(to_tile, q.cargo)) {
			if (Util.contains(here, type)) types.append(type);
		}
		if (types.len() == 0) return false;
		local reach = AIOrder.GetOrderDistance(AIVehicle.VT_AIR, from_tile, to_tile);
		local flight = Airports.flightFactor(from_tile, to_tile);
		local range = AIEngine.GetMaximumOrderDistance(q.engine);
		if (!Util.contains(types, q.airport) || (range > 0 && range <= reach)) {
			local other = quote(q.cargo, q.distance, q.supply, q.two_way, { types = types, min_reach = reach, flight = flight });
			if (other == null) return false;
			adopt(q, other);
		}
		q.flight = flight;
		q.supply = withinReach(q, from_tile, to_tile);
		resize(q);
		return q.value > 0;
	}
}
