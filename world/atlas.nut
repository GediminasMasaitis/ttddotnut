/*
 * ttddotnut - world/atlas.nut
 * What is known about the map's towns and industries beyond what the game
 * tells directly: who produces and accepts what, smoothed output of processing
 * industries, and the memory of places and pairs that failed.
 */

Atlas <- {
	type_makes = null,     /* industry type -> { cargo -> true } */
	source_lists = null,   /* cargo -> array of Node, refreshed now and then */
	sink_lists = null,
	lists_date = 0,
	history = null,        /* "industry:cargo" -> array of monthly outputs (processors only) */
	sampled_month = -1,
	bans = null,           /* Memo of failed sites and pairs */
	shy = null,            /* Memo: node keys whose search found nothing */
	nodes = null,          /* node key -> its Node, made once (a Node never changes) */

	function setup() {
		type_makes = {};
		source_lists = {};
		sink_lists = {};
		history = {};
		bans = Memo();
		shy = Memo();
		nodes = {};
	}

	function node(key) {
		if (key in nodes) return nodes[key];
		local id = key.slice(1).tointeger();
		local made = Node(key[0] == 'T' ? Node.TOWN : Node.INDUSTRY, id);
		nodes[key] <- made;
		return made;
	}

	function town(id) { return Node(Node.TOWN, id); }
	function industry(id) { return Node(Node.INDUSTRY, id); }

	function industryMakes(id, cargo) {
		local kind = AIIndustry.GetIndustryType(id);
		if (!(kind in type_makes)) {
			local made = {};
			foreach (c, _ in AIIndustryType.GetProducedCargo(kind)) made[c] <- true;
			type_makes[kind] <- made;
		}
		return cargo in type_makes[kind];
	}

	function staleLists() {
		if (AIDate.GetCurrentDate() - lists_date > 120) {
			source_lists = {};
			sink_lists = {};
			lists_date = AIDate.GetCurrentDate();
		}
	}

	/* Everything that produces a cargo. */
	function sources(cargo) {
		staleLists();
		if (cargo in source_lists) return source_lists[cargo];
		local out = [];
		foreach (id, _ in AIIndustryList_CargoProducing(cargo)) out.append(Node(Node.INDUSTRY, id));
		if (Cargos.isTownMade(cargo)) {
			local towns = AITownList();
			towns.Valuate(AITown.GetPopulation);
			towns.KeepAboveValue(200);
			towns.Sort(AIList.SORT_BY_VALUE, false);
			foreach (id, _ in towns) out.append(Node(Node.TOWN, id));
		}
		source_lists[cargo] <- out;
		return out;
	}

	/* Everything that accepts a cargo at the moment. */
	function sinks(cargo) {
		staleLists();
		if (cargo in sink_lists) return sink_lists[cargo];
		local out = [];
		if (Cargos.facts[cargo].effect != AICargo.TE_NONE) {
			local towns = AITownList();
			towns.Valuate(AITown.GetPopulation);
			towns.Sort(AIList.SORT_BY_VALUE, false);
			foreach (id, _ in towns) {
				local candidate = Node(Node.TOWN, id);
				if (candidate.takes(cargo)) out.append(candidate);
			}
		}
		foreach (id, _ in AIIndustryList_CargoAccepting(cargo)) {
			if (AIIndustry.IsCargoAccepted(id, cargo) == AIIndustry.CAS_ACCEPTED) out.append(Node(Node.INDUSTRY, id));
		}
		sink_lists[cargo] <- out;
		return out;
	}

	/* Once a month: note what processing industries made, for a steadier figure. */
	function monthly() {
		local month = AIDate.GetYear(AIDate.GetCurrentDate()) * 12 + AIDate.GetMonth(AIDate.GetCurrentDate());
		if (month == sampled_month) return;
		sampled_month = month;
		foreach (id, _ in AIIndustryList()) {
			if (!AIIndustryType.IsProcessingIndustry(AIIndustry.GetIndustryType(id))) continue;
			foreach (cargo, _ in AICargoList_IndustryProducing(id)) {
				local slot = id + ":" + cargo;
				if (!(slot in history)) history[slot] <- [];
				local series = history[slot];
				series.append(AIIndustry.GetLastMonthProduction(id, cargo));
				if (series.len() > 12) series.remove(0);
			}
		}
	}

	function meanOutput(id, cargo) {
		local slot = id + ":" + cargo;
		if (!(slot in history)) return 0;
		local series = history[slot];
		if (series.len() == 0) return 0;
		return Util.sumOf(series) / series.len();
	}

	/* Cargo a month our lines are set to deliver into a node. */
	function inflow(target) {
		local total = 0;
		foreach (line in Lines.deliveringTo(target.key)) {
			total += line.delivered(line.cargo);
		}
		return total;
	}

	/*
	 * Extra income per unit of `cargo` delivered into `target`: a processing
	 * industry turns it into output, and if one of our lines hauls that output
	 * and still has room, the delivery earns again further down.
	 */
	function cascade(target, cargo) {
		if (!target.isProcessor()) return 0;
		local bonus = 0;
		foreach (made in target.madeCargos()) {
			foreach (line in Lines.loadingAt(target.key, made)) {
				if (line.quote == null || !line.wantsMore(made)) continue;
				local unit = ("unit_income" in line.quote) ? line.quote.unit_income : 0;
				local per_unit = unit - line.costPerUnit();
				if (per_unit > bonus) bonus = per_unit;
			}
		}
		return bonus * 7 / 10;
	}

	function industryClosed(id) {
		source_lists = {};
		sink_lists = {};
		local dead = [];
		foreach (slot, _ in history) {
			if (slot.find(id + ":") == 0) dead.append(slot);
		}
		foreach (slot in dead) delete history[slot];
	}

	function industryOpened(id) {
		source_lists = {};
		sink_lists = {};
	}

	/* --- memory of failures --- */

	function banSite(key, cargo, mode, days) {
		bans.remember("s:" + key + ":" + cargo + ":" + mode, days);
	}

	function siteBanned(key, cargo, mode) {
		return bans.has("s:" + key + ":" + cargo + ":" + mode);
	}

	/* a and b name the two ends: node keys or "S<station id>". */
	function banPair(a, b, mode, days) {
		bans.remember("p:" + a + ":" + b + ":" + mode, days);
		bans.remember("p:" + b + ":" + a + ":" + mode, days);
	}

	function pairBanned(a, b, mode) {
		return bans.has("p:" + a + ":" + b + ":" + mode);
	}

	function pack() {
		return { bans = bans.pack(), shy = shy.pack(), history = history };
	}

	function unpack(data) {
		if (data == null) return;
		bans.unpack(data.bans);
		shy.unpack(data.shy);
		if ("history" in data && data.history != null) history = data.history;
	}
}
