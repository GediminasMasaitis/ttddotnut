/*
 * ttddotnut - air/air_builder.nut
 * Builds an air line from a plan: picks the airport type that fits at both
 * places (falling back to a smaller one), uses an own airport with room or
 * builds a new one at each end, and puts the first aircraft in the air.
 */

AirBuilder <- {
	function build(plan) {
		if (plan.kind == "feeder" || plan.dst == null) {
			plan.failure = "other";
			return null;
		}
		Airports.busy = true;
		local line = assemble(plan);
		Airports.busy = false;
		return line;
	}

	/*
	 * Have the money for the airports and the first two aircraft in hand before
	 * anything is built; an airport without aircraft only costs.
	 */
	function funded(q) {
		local need = Airports.pairCost(q.airport) / 2 + 2 * q.price;
		return Bank.await(need, 100);
	}

	function assemble(plan) {
		if (!funded(plan.quote)) {
			plan.failure = "money";
			return null;
		}
		local journal = Act.begin();
		local ends = settle(plan, journal);
		if (ends == null) {
			Act.abort(journal);
			return null;
		}
		local line = makeLine(plan, ends);
		if (line.quote.income <= 0) {
			/* With the airports where they had to go, the line would not pay. */
			Act.abort(journal);
			plan.failure = "other";
			return null;
		}
		plan.failure = null;
		line.building = true;
		Lines.enroll(line);
		if (!line.launch()) {
			Lines.forget(line);
			AIGroup.DeleteGroup(line.group);
			Act.abort(journal);
			plan.failure = "money";
			return null;
		}
		Act.commit(journal);
		foreach (other in Airports.usersOf(line.src_station)) {
			if (other != line) other.networkChanged();
		}
		foreach (other in Airports.usersOf(line.dst_station)) {
			if (other != line) other.networkChanged();
		}
		local wider = ends.new_src && widen(plan.src, line.src_station, plan.cargo);
		if (ends.new_dst && widen(plan.dst, line.dst_station, plan.cargo)) wider = true;
		/* More of the towns is within reach now: have the line take a fresh look at itself. */
		if (wider) line.networkChanged();
		line.building = false;
		return line;
	}

	/* Let a new town airport collect from the streets around it as well. True when it now does. */
	function widen(node, station, cargo) {
		if (!node.isTown() || !Cargos.isTownMade(cargo) || !AirMode.loaded("TownReach")) return false;
		return TownReach.widen(station, node.id) > 0;
	}

	/*
	 * Choose the airport type and get an airport at both ends. Returns
	 * { design, src, dst, new_src, new_dst } with the two stations and whether
	 * they were built just now, or null with plan.failure set.
	 */
	function settle(plan, journal) {
		plan.failure = "other";
		local wanted = plan.quote.airport;
		/* The type may have gone off the market since the plan was made. */
		local types = AIAirport.IsValidAirportType(wanted) ? Airports.downFrom(wanted) : Airports.available();
		foreach (type in types) {
			local design = type == wanted ? plan.quote : redone(plan, type);
			if (design == null) break;
			local far = locate(plan, plan.dst, type, plan.two_way, true, "site_dst");
			if (far == null) continue;
			local near = locate(plan, plan.src, type, true, plan.two_way, "site_src");
			if (near == null) continue;
			if (!secure(far, journal)) {
				plan.failure = "site_dst";
				return null;
			}
			if (!secure(near, journal)) {
				plan.failure = "site_src";
				return null;
			}
			return { design = design, src = near.station, dst = far.station, new_src = near.sites != null, new_dst = far.sites != null };
		}
		return null;
	}

	/* The plan's design redone for another airport type; null when that does not pay. */
	function redone(plan, type) {
		local q = plan.quote;
		local other = AirModel.quote(plan.cargo, q.distance, q.supply, plan.two_way, { types = [type], flight = q.flight });
		if (other == null) return null;
		local design = clone q;
		AirModel.adopt(design, other);
		AirModel.resize(design);
		return design.value > 0 ? design : null;
	}

	/*
	 * Where the airport of one end will be: an own airport with room, or sites
	 * for a new one. Null, with plan.failure set, when the place has neither.
	 */
	function locate(plan, node, type, gives, takes, reason) {
		local shared = Airports.shareAt(node.tile(), type, plan.cargo);
		if (shared != -1) return { station = shared, sites = null };
		if (!Airports.slotAt(node.tile(), type)) {
			/* The town council allows no further airport; that can change soon. */
			plan.failure = "other";
			Act.last_error = AIError.ERR_LOCAL_AUTHORITY_REFUSES;
			return null;
		}
		local sites = Airports.scout(node, type, plan.cargo, gives, takes);
		if (sites.len() > 0) return { station = -1, sites = sites };
		plan.failure = reason;
		Airports.banLevel(node.tile(), type);
		return null;
	}

	function secure(end, journal) {
		if (end.station == -1) end.station = Airports.raise(end.sites, journal);
		return end.station != -1;
	}

	/* What the airport of an end can expect to collect a month, going by what the place makes today. */
	function prospectAt(node, station, cargo) {
		local amount = node.offer(cargo, "air");
		if (!node.isTown() || !Cargos.isTownMade(cargo)) return amount;
		return amount * Airports.catchShare(station, node.id, cargo) / 100;
	}

	/* The line record, with the design fitted to the airports as they were built. */
	function makeLine(plan, ends) {
		local line = AirLine();
		line.cargo = plan.cargo;
		line.cargos = [plan.cargo];
		line.two_way = plan.two_way;
		line.full_load_dst = plan.two_way;
		line.src_key = plan.src.key;
		line.dst_key = plan.dst.key;
		line.src_station = ends.src;
		line.dst_station = ends.dst;
		line.src_depot = Airports.hangarOf(ends.src);
		line.dst_depot = Airports.hangarOf(ends.dst);
		line.design_date = AIDate.GetCurrentDate();

		local design = ends.design;
		local from = Airports.fieldOf(ends.src);
		local to = Airports.fieldOf(ends.dst);
		local supply = prospectAt(plan.src, ends.src, plan.cargo);
		if (plan.two_way) supply = Util.lesser(supply, prospectAt(plan.dst, ends.dst, plan.cargo));
		design.supply = Util.greater(1, supply);
		design.distance = AIMap.DistanceManhattan(from, to);
		design.pay_distance = design.distance;
		design.flight = Airports.flightFactor(from, to);
		design.span = Util.greater(Airports.spanAt(ends.src, 1), Airports.spanAt(ends.dst, 1));
		design.existing = true;
		AirModel.resize(design);
		line.quote = design;
		return line;
	}
}
