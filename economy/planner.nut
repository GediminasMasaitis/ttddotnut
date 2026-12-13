/*
 * ttddotnut - economy/planner.nut
 * Finds things worth building and prices them.
 *
 * Everything the company might build next becomes a "plan": a table
 *   kind      "line"    a new service between two places
 *             "feeder"  a service bringing cargo to the station of an existing line
 *             "supply"  a service delivering input to an industry we haul from
 *   mode      mode key
 *   cargo     main cargo
 *   src       Node the cargo comes from
 *   dst       Node it goes to (null for feeders)
 *   into      id of the line that is fed (feeders), else -1
 *   station   station the feeder unloads at (feeders), else -1
 *   two_way   both ends give and take the cargo
 *   supply    units a month the appraisal assumed
 *   extras    other cargos the same vehicles can carry: [{ cargo, supply }]
 *   quote     the appraisal (see economy/econ.nut); quote.value ranks the plan
 *   fixed_dst the destination must not be changed by the mode
 *   failure   set by Mode.build() when it returns null
 * All plans wait in one queue, best value first.
 */

Planner <- {
	DISTANCES = null,
	SUPPLIES = [10, 20, 30, 50, 80, 130, 210, 340, 550, 890, 1440, 2330],
	DISTANCE_SPLITS = null, /* see splits() */
	SUPPLY_SPLITS = null,
	MIN_SUPPLY = 27,       /* below this a monthly amount is not worth a line */

	surface = null,        /* generic quotes by mode, cargo, distance step, supply step */
	surface_reach = 0,
	surface_goal = -1,
	bands = null,          /* cargo -> rows { mode, step, value }, best first */
	queue = null,
	queue_sorted = true,
	seen_pairs = null,

	function setup() {
		DISTANCES = [20, 30];
		local longest = Util.greater(Grid.width, Grid.height);
		while (DISTANCES.top() < longest) {
			local n = DISTANCES.len();
			DISTANCES.append(DISTANCES[n - 1] + DISTANCES[n - 2]);
		}
		DISTANCE_SPLITS = splits(DISTANCES);
		SUPPLY_SPLITS = splits(SUPPLIES);
		surface = {};
		bands = {};
		queue = [];
		seen_pairs = {};
	}

	/*
	 * For ascending samples: the sums of neighbours. A value is nearer to the
	 * upper of two neighbours exactly when twice the value is above their sum.
	 */
	function splits(samples) {
		local out = [];
		for (local i = 1; i < samples.len(); i++) out.append(samples[i - 1] + samples[i]);
		return out;
	}

	/* Index of the sample nearest to a value (the lower one when two are as near), given the samples' splits(). */
	function nearest(sums, value) {
		local twice = 2 * value;
		local count = sums.len();
		local i = 0;
		while (i < count && twice > sums[i]) i++;
		return i;
	}

	/* Forget priced designs when money, the goal or the engines changed. */
	function refreshSurface(force = false) {
		local reach = Bank.reach();
		local moved = abs(reach - surface_reach) * 4 > Util.greater(surface_reach, 1);
		if (force || moved || surface_goal != Econ.goal) {
			surface = {};
			surface_reach = reach;
			surface_goal = Econ.goal;
		}
	}

	/* The best design of a mode at a sample distance and supply; cached. */
	function generic(mode, cargo, d_step, s_step, two_way) {
		local slot = mode.key + ":" + cargo + ":" + d_step + ":" + s_step + ":" + (two_way ? 1 : 0);
		if (slot in surface) {
			local known = surface[slot];
			if (known == false) return null;
			if (AIEngine.IsBuildable(known.engine)) return known;
		}
		local q = mode.quote(cargo, DISTANCES[d_step], SUPPLIES[s_step], two_way, {});
		surface[slot] <- (q == null ? false : q);
		return q;
	}

	/*
	 * Price one concrete flow. `context` may hold pay_distance, transit_extra,
	 * cascade, onward_cost, onward_fleet for flows that are part of a chain.
	 */
	function appraise(mode, cargo, from_tile, to_tile, supply, two_way, context = null) {
		local distance = AIMap.DistanceManhattan(from_tile, to_tile);
		if (distance < 12 || supply < 1) return null;
		local base = generic(mode, cargo, nearest(DISTANCE_SPLITS, distance), nearest(SUPPLY_SPLITS, supply), two_way);
		if (base == null) return null;
		local q = clone base;
		q.distance = distance;
		q.pay_distance = distance;
		q.supply = supply;
		if (context != null) {
			foreach (field, value in context) q[field] <- value;
		}
		mode.resize(q);
		return q;
	}

	/* Trains (and whatever else declares it) also carry the side cargos of a pair. */
	function addExtras(plan, mode) {
		if (!("multi_cargo" in mode) || !mode.multi_cargo) return;
		local q = plan.quote;
		local from = plan.src.tile();
		local to = plan.dst != null ? plan.dst.tile() : AIBaseStation.GetLocation(plan.station);
		foreach (other in plan.src.madeCargos()) {
			if (other == plan.cargo || !Rules.cargoAllowed(other)) continue;
			if (plan.dst == null || !plan.dst.takes(other)) continue;
			if (plan.two_way && !(plan.dst.makes(other) && plan.src.takes(other))) continue;
			if (!plan.src.open(other, mode.key)) continue;
			local amount = plan.src.offer(other, mode.key);
			if (plan.two_way) amount = Util.lesser(amount, plan.dst.offer(other, mode.key));
			if (amount < 10) continue;
			local side = appraise(mode, other, from, to, amount, plan.two_way);
			if (side == null || side.income <= 0) continue;
			plan.extras.append({ cargo = other, supply = amount });
			q.income += side.income;
			q.outlay += side.price * side.fleet;
		}
		if (plan.extras.len() > 0) {
			q.roi = q.income * 1000 / Util.greater(1, q.outlay);
			q.pace = q.income / Util.greater(1, q.build_days + 3 * q.fleet);
			q.value = Econ.goal == Econ.GOAL_PACE ? q.pace : q.roi;
		}
	}

	/* ---- the queue ---- */

	function push(plan) {
		queue.append(plan);
		queue_sorted = false;
	}

	/*
	 * Put the queue in order: best value first, and of plans worth the same
	 * the one that has waited longer. The order is worked out by an AIList,
	 * which sorts at no cost; sorting the array with a compare function took
	 * thousands of opcodes every time a build added its follow-up plans.
	 */
	function tidy() {
		if (queue_sorted) return;
		local order = AIList();
		/* On equal values a list sorted downwards gives the larger item first: hence the negative positions. */
		foreach (position, plan in queue) order.AddItem(-position, plan.quote.value.tointeger());
		order.Sort(AIList.SORT_BY_VALUE, false);
		local sorted = [];
		foreach (item, _ in order) sorted.append(queue[-item]);
		queue = sorted;
		queue_sorted = true;
	}

	function peek() {
		tidy();
		return queue.len() > 0 ? queue[0] : null;
	}

	function pop() {
		tidy();
		return queue.len() > 0 ? queue.remove(0) : null;
	}

	function clear() {
		queue = [];
		queue_sorted = true;
		seen_pairs = {};
	}

	function makePlan(kind, mode, cargo, src, dst, two_way, supply, q) {
		return {
			kind = kind, mode = mode.key, cargo = cargo, src = src, dst = dst,
			into = -1, station = -1, two_way = two_way, supply = supply,
			extras = [], quote = q, fixed_dst = kind != "line", failure = null
		};
	}

	function describe(plan) {
		local to = plan.dst != null ? plan.dst.name() : "[" + AIBaseStation.GetName(plan.station) + "]";
		return plan.kind + " " + plan.mode + " " + Cargos.label(plan.cargo) + " " + plan.src.name()
			+ (plan.two_way ? " <> " : " > ") + to + " value " + plan.quote.value
			+ " income " + plan.quote.income + " outlay " + plan.quote.outlay + " x" + plan.quote.fleet;
	}

	/* ---- ranking the sources ---- */

	/*
	 * For every cargo: how well does each mode do at each sample distance
	 * (the "bands"), and which producers are worth a closer look.
	 * Returns entries { cargo, node, supply, score }, best first.
	 */
	function rankSources() {
		local entries = [];
		bands = {};
		foreach (cargo in Cargos.ids) {
			if (!Rules.cargoAllowed(cargo)) continue;
			Duty.pulse();
			local town_made = Cargos.isTownMade(cargo);
			local found = [];
			local top_supply = 0;
			foreach (candidate in Atlas.sources(cargo)) {
				if (!candidate.alive() || Atlas.shy.has(candidate.key + ":" + cargo)) continue;
				local amount = candidate.offer(cargo, "rail");
				if (amount < MIN_SUPPLY) continue;
				if (amount > top_supply) top_supply = amount;
				found.append({ cargo = cargo, node = candidate, supply = amount, score = 0 });
			}
			if (found.len() == 0) continue;
			local standard = Econ.goal == Econ.GOAL_CAPITAL ? top_supply : 890;
			local s_step = nearest(SUPPLY_SPLITS, standard);
			local rows = [];
			local best = 0;
			foreach (mode in Modes.list) {
				if (!Modes.roomForLine(mode)) continue;
				for (local d = 0; d < DISTANCES.len(); d++) {
					local q = generic(mode, cargo, d, s_step, town_made);
					if (q == null || q.value <= 0) continue;
					rows.append({ mode = mode, step = d, value = q.value });
					if (q.value > best) best = q.value;
				}
			}
			if (rows.len() == 0) continue;
			Util.sortDescending(rows, "value");
			bands[cargo] <- rows;
			foreach (entry in found) {
				local amount = Util.lesser(entry.supply, 1000);
				entry.score = best * 1000 + amount;
			}
			Util.sortDescending(found, "score");
			local keep = Util.greater(16, 128 / Cargos.ids.len());
			for (local i = 0; i < found.len() && i < keep; i++) entries.append(found[i]);
		}
		Util.sortDescending(entries, "score");
		return entries;
	}

	/* ---- pairing a source with destinations ---- */

	/*
	 * Find the best partners for one producer. `into_node` set means the
	 * destination is fixed (supply plans) and `entry.node` is searched among
	 * the producers instead.
	 */
	function partnersFor(entry, max_result, kind = "line") {
		local cargo = entry.cargo;
		local origin = entry.node;
		if (!(cargo in bands)) return [];
		local origin_tile = origin.tile();
		local town_made = Cargos.isTownMade(cargo);
		local budget = max_result * (town_made ? 4 : 2);

		/* Sort the possible partners into distance steps once. */
		local by_step = {};
		foreach (partner in Atlas.sinks(cargo)) {
			if (partner.key == origin.key) continue;
			local distance = AIMap.DistanceManhattan(origin_tile, partner.tile());
			if (distance < 15) continue;
			local step = nearest(DISTANCE_SPLITS, distance);
			if (!(step in by_step)) by_step[step] <- [];
			by_step[step].append(partner);
		}

		local found = [];
		foreach (row in bands[cargo]) {
			if (found.len() >= budget) break;
			if (!(row.step in by_step)) continue;
			local mode = row.mode;
			if (!Modes.roomForLine(mode)) continue;
			if (Atlas.siteBanned(origin.key, cargo, mode.key) || !origin.open(cargo, mode.key)) continue;
			local own = origin.offer(cargo, mode.key);
			if (own < MIN_SUPPLY) continue;
			foreach (partner in by_step[row.step]) {
				if (found.len() >= budget) break;
				if (Atlas.siteBanned(partner.key, cargo, mode.key)) continue;
				if (Atlas.pairBanned(origin.key, partner.key, mode.key)) continue;
				local two_way = town_made && origin.isTown() && partner.isTown()
					|| (origin.takes(cargo) && partner.makes(cargo) && origin.makes(cargo));
				local amount = own;
				if (two_way) {
					if (!partner.open(cargo, mode.key)) continue;
					local pair_key = origin.key < partner.key ? origin.key + partner.key : partner.key + origin.key;
					if ((pair_key + cargo + mode.key) in seen_pairs) continue;
					seen_pairs[pair_key + cargo + mode.key] <- true;
					local theirs = partner.offer(cargo, mode.key);
					local lesser = Util.lesser(own, theirs);
					amount = mode.key == "rail" ? (2 * own + lesser) / 3 : lesser;
				}
				if (amount < MIN_SUPPLY) continue;
				local context = null;
				if (!two_way && partner.isProcessor()) {
					local bonus = Atlas.cascade(partner, cargo);
					if (bonus > 0) context = { cascade = bonus };
				}
				local q = appraise(mode, cargo, origin_tile, partner.tile(), amount, two_way, context);
				if (q == null || q.value <= 0) continue;
				local plan = makePlan(kind, mode, cargo, origin, partner, two_way, amount, q);
				addExtras(plan, mode);
				found.append(plan);
			}
		}

		found.sort(function(a, b) {
			if (a.quote.value > b.quote.value) return -1;
			if (a.quote.value < b.quote.value) return 1;
			return 0;
		});
		local chosen = [];
		foreach (plan in found) {
			if (chosen.len() >= max_result) break;
			local mode = Modes.byKey(plan.mode);
			if (!mode.suits(plan.quote, origin_tile, plan.dst.tile())) continue;
			if (plan.quote.value <= 0) continue;
			chosen.append(plan);
		}
		if (chosen.len() == 0 && kind == "line") Atlas.shy.remember(origin.key + ":" + cargo, 400);
		return chosen;
	}

	/*
	 * A generator walking the ranked sources; every resume prices one source
	 * and pushes its plans. Yields the number of plans found so far.
	 */
	function survey() {
		local ranked = rankSources();
		local count = 0;
		foreach (entry in ranked) {
			local plans = partnersFor(entry, 4);
			foreach (plan in plans) {
				push(plan);
				count++;
			}
			yield count;
		}
		return null;
	}

	/* ---- plans that grow what already exists ---- */

	/* Which modes may bring cargo to a line of the given mode. */
	function feederModes(trunk_mode) {
		if (trunk_mode == "rail" || trunk_mode == "water") return ["road", "rail", "water"];
		if (trunk_mode == "air") return ["road"];
		return [];
	}

	/* Services that would bring more cargo to one end of an existing line. */
	function feedersFor(trunk, fresh = false) {
		local plans = [];
		if (!trunk.active() || trunk.isShuttle() || trunk.isFeeder()) return plans;
		local ends = [[trunk.src_station, trunk.dst_station, trunk.src_key]];
		if (trunk.two_way) ends.append([trunk.dst_station, trunk.src_station, trunk.dst_key]);
		local trunk_length = trunk.quote != null ? trunk.quote.distance : 100;
		foreach (end in ends) {
			if (!AIStation.IsValidStation(end[0]) || !AIStation.IsValidStation(end[1])) continue;
			local fed_tile = AIBaseStation.GetLocation(end[0]);
			local far_tile = trunk.two_way ? AIBaseStation.GetLocation(end[1]) : trunk.finalTile();
			foreach (key in feederModes(trunk.mode)) {
				local mode = Modes.byKey(key);
				if (mode == null || !Modes.roomForFeeder(mode)) continue;
				local radius = key == "road" ? 200 : 500;
				if (Econ.goal == Econ.GOAL_CAPITAL) radius = Util.greater(100, Util.lesser(radius, trunk_length / 2));
				if (trunk.two_way) radius = Util.lesser(radius, trunk_length / 2);
				foreach (cargo in trunk.cargos) {
					if (!fresh && !trunk.wantsMore(cargo)) continue;
					local room = fresh ? trunk.lineCapacity() / 3 : trunk.spare(cargo);
					foreach (origin in Atlas.sources(cargo)) {
						if (origin.key == end[2] || origin.key == trunk.src_key || origin.key == trunk.dst_key) continue;
						local origin_tile = origin.tile();
						local near = AIMap.DistanceManhattan(origin_tile, fed_tile);
						if (near > radius || near < 15) continue;
						local far = AIMap.DistanceManhattan(origin_tile, far_tile);
						if (far * 2 <= near * 3) continue;
						if (!origin.alive() || !origin.open(cargo, key)) continue;
						if (Atlas.siteBanned(origin.key, cargo, key) || Atlas.pairBanned(origin.key, "S" + end[0], key)) continue;
						local amount = Util.lesser(room, origin.offer(cargo, key));
						if (amount < 20) continue;
						local context = {
							pay_distance = far,
							transit_extra = trunk.transitDays(),
							onward_cost = trunk.costPerUnit(),
							feeder = true
						};
						local q = appraise(mode, cargo, origin_tile, fed_tile, amount, false, context);
						if (q == null || q.value <= 0) continue;
						if (!mode.suits(q, origin_tile, fed_tile) || q.value <= 0) continue;
						local plan = makePlan("feeder", mode, cargo, origin, null, false, amount, q);
						plan.into = trunk.id;
						plan.station = end[0];
						plans.append(plan);
					}
					Duty.pulse();
				}
			}
		}
		plans.sort(function(a, b) {
			if (a.quote.value > b.quote.value) return -1;
			if (a.quote.value < b.quote.value) return 1;
			return 0;
		});
		if (plans.len() > 6) plans.resize(6);
		return plans;
	}

	/* Services delivering input to the processing industry a line loads at. */
	function suppliesFor(trunk) {
		local plans = [];
		if (trunk.src_key == null || !trunk.active()) return plans;
		local factory = Atlas.node(trunk.src_key);
		if (!factory.isProcessor() || !factory.alive() || !trunk.wantsMore(trunk.cargo)) return plans;
		local factory_tile = factory.tile();
		foreach (input in factory.takenCargos()) {
			if (!Rules.cargoAllowed(input) || !factory.takes(input)) continue;
			local bonus = Atlas.cascade(factory, input);
			foreach (origin in Atlas.sources(input)) {
				if (!origin.alive() || origin.key == factory.key) continue;
				local origin_tile = origin.tile();
				foreach (mode in Modes.list) {
					if (!Modes.roomForFeeder(mode) || mode.key == "air") continue;
					if (!origin.open(input, mode.key) || Atlas.pairBanned(origin.key, factory.key, mode.key)) continue;
					if (Atlas.siteBanned(origin.key, input, mode.key) || Atlas.siteBanned(factory.key, input, mode.key)) continue;
					local amount = origin.offer(input, mode.key);
					if (amount < MIN_SUPPLY) continue;
					local q = appraise(mode, input, origin_tile, factory_tile, amount, false, { cascade = bonus });
					if (q == null || q.value <= 0) continue;
					if (!mode.suits(q, origin_tile, factory_tile) || q.value <= 0) continue;
					plans.append(makePlan("supply", mode, input, origin, factory, false, amount, q));
				}
			}
			Duty.pulse();
		}
		plans.sort(function(a, b) {
			if (a.quote.value > b.quote.value) return -1;
			if (a.quote.value < b.quote.value) return 1;
			return 0;
		});
		if (plans.len() > 6) plans.resize(6);
		return plans;
	}

	/* Services carrying away what the industry at the end of a line makes. */
	function onwardFor(line) {
		local plans = [];
		if (line.dst_key == null || line.isFeeder()) return plans;
		local factory = Atlas.node(line.dst_key);
		if (!factory.isProcessor() || !factory.alive()) return plans;
		foreach (made in factory.madeCargos()) {
			if (!Rules.cargoAllowed(made) || !(made in bands)) continue;
			local amount = Util.greater(factory.offer(made, "rail"), Atlas.inflow(factory));
			if (amount < MIN_SUPPLY) continue;
			local entry = { cargo = made, node = factory, supply = amount, score = 0 };
			foreach (plan in partnersFor(entry, 4, "line")) plans.append(plan);
		}
		return plans;
	}

	/* Everything a newly built line makes worth considering; pushed to the queue. */
	function followUps(line) {
		local added = 0;
		foreach (plan in feedersFor(line, true)) { push(plan); added++; }
		foreach (plan in suppliesFor(line)) { push(plan); added++; }
		foreach (plan in onwardFor(line)) { push(plan); added++; }
		return added;
	}
}
