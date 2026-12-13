/*
 * ttddotnut - world/node.nut
 * A Node is a place cargo comes from or goes to: a town or an industry.
 * Nodes are small value objects; all lasting knowledge about them lives in
 * the Atlas, keyed by Node.key ("T<town id>" or "I<industry id>").
 */

class Node {
	static TOWN = 0;
	static INDUSTRY = 1;

	kind = 0;
	id = 0;
	key = null;

	constructor(node_kind, node_id) {
		kind = node_kind;
		id = node_id;
		key = (node_kind == 0 ? "T" : "I") + node_id;
	}

	function isTown() { return kind == 0; }
	function isIndustry() { return kind == 1; }

	function tile() {
		return kind == 0 ? AITown.GetLocation(id) : AIIndustry.GetLocation(id);
	}

	function name() {
		return kind == 0 ? AITown.GetName(id) : AIIndustry.GetName(id);
	}

	function alive() {
		if (kind == 0) return AITown.IsValidTown(id);
		return AIIndustry.IsValidIndustry(id);
	}

	function population() {
		return kind == 0 ? AITown.GetPopulation(id) : 0;
	}

	/* An industry that turns delivered cargo into its output. */
	function isProcessor() {
		if (kind == 0) return false;
		return AIIndustryType.IsProcessingIndustry(AIIndustry.GetIndustryType(id));
	}

	function isRaw() {
		if (kind == 0) return false;
		return AIIndustryType.IsRawIndustry(AIIndustry.GetIndustryType(id));
	}

	/* Has a dock or heliport of its own (oil rigs). */
	function hasOwnStation() {
		if (kind == 0) return false;
		return AIIndustry.HasDock(id) || AIIndustry.HasHeliport(id);
	}

	function makes(cargo) {
		if (kind == 0) return Cargos.isTownMade(cargo) && AITown.GetPopulation(id) > 200;
		return Atlas.industryMakes(id, cargo);
	}

	/* Accepts the cargo right now. */
	function takes(cargo) {
		if (kind == 1) return AIIndustry.IsCargoAccepted(id, cargo) == AIIndustry.CAS_ACCEPTED;
		local effect = Cargos.facts[cargo].effect;
		if (effect == AICargo.TE_NONE) return false;
		local people = AITown.GetPopulation(id);
		if (!Cargos.isTownMade(cargo) && people < 1200) return false;
		local reach = people > 4000 ? 6 : (people > 1500 ? 4 : 3);
		return AITile.GetCargoAcceptance(AITown.GetLocation(id), cargo, 1, 1, reach) >= 8;
	}

	function madeCargos() {
		if (kind == 0) {
			local out = [];
			if (Cargos.passengers != -1) out.append(Cargos.passengers);
			if (Cargos.mail != -1) out.append(Cargos.mail);
			return out;
		}
		return Util.itemsOf(AICargoList_IndustryProducing(id));
	}

	function takenCargos() {
		if (kind == 1) return Util.itemsOf(AICargoList_IndustryAccepting(id));
		local out = [];
		foreach (cargo in Cargos.ids) {
			if (Cargos.facts[cargo].effect != AICargo.TE_NONE && takes(cargo)) out.append(cargo);
		}
		return out;
	}

	/* Units made last month (smoothed for cargo that depends on deliveries). */
	function output(cargo) {
		if (kind == 0) {
			local made = AITown.GetLastMonthProduction(id, cargo);
			local people = AITown.GetPopulation(id);
			if (made > people) made = people / (cargo == Cargos.passengers ? 8 : 16);
			return made;
		}
		local made = AIIndustry.GetLastMonthProduction(id, cargo);
		if (isProcessor()) {
			local mean = Atlas.meanOutput(id, cargo);
			if (mean > made) made = mean;
			local fed = Atlas.inflow(this);
			if (fed > made) made = fed;
		}
		return made;
	}

	/* Share of last month's output that somebody carried away, 0..100. */
	function carriedShare(cargo) {
		if (kind == 0) return AITown.GetLastMonthTransportedPercentage(id, cargo);
		return AIIndustry.GetLastMonthTransportedPercentage(id, cargo);
	}

	/* The most one station can collect from a town in a month. */
	function townCatch(cargo, mode) {
		local top;
		if (Rules.distant_join) {
			top = 200 + 2 * Rules.station_spread * Rules.station_spread;
		} else {
			top = mode == "road" ? 100 : 200;
			if (AITown.GetPopulation(id) < 700) top /= 2;
		}
		if (cargo != Cargos.passengers) top = top * 2 / 5;
		return top;
	}

	/*
	 * Units a month a new line of `mode` could expect to pick up here today,
	 * after sharing with rivals and with our own lines.
	 */
	function offer(cargo, mode) {
		local made = output(cargo);
		if (made <= 0) return 0;
		if (kind == 0) {
			local top = townCatch(cargo, mode);
			if (made > top) made = top;
		}
		local ours = Lines.loadingAt(key, cargo).len();
		if (ours == 0) return made * 70 / (carriedShare(cargo) + 70);
		return made / (ours + 1);
	}

	/* What the offer may grow into once the place is well served. */
	function prospect(cargo, mode) {
		local now = offer(cargo, mode);
		if (kind == 1 && !isRaw() && !isProcessor()) return now;
		return now * 3 / 2;
	}

	/* May another line of `mode` start picking this cargo up here? */
	function open(cargo, mode) {
		if (!alive()) return false;
		if (mode == "air" && !Rules.infra_upkeep) return true;
		local users = Lines.loadingAt(key, cargo);
		if (kind == 0) {
			local stations = {};
			foreach (line in users) stations[line.stationAt(key)] <- true;
			return stations.len() < AITown.GetPopulation(id) / 10000 + 1;
		}
		foreach (line in users) {
			if (line.isShuttle()) continue;
			if (!line.saturated(cargo)) return false;
		}
		return true;
	}

	function _tostring() {
		return name();
	}
}
