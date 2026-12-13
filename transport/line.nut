/*
 * ttddotnut - transport/line.nut
 * A Line is one service: vehicles of one mode carrying cargo from a source
 * station to a destination station. Every mode derives its own line class
 * from Line. The planner only ever talks to this interface.
 *
 * Lines - the registry of all lines, with the lookups the planner needs. The
 *         lookups by node, station and mode go through an index, because the
 *         survey asks them tens of thousands of times.
 *
 * A "feeder" unloads at the source station of another line (its `feeds` id)
 * instead of at an accepting place; the cargo travels on with that line.
 */

class Line {
	static OPEN = 0;       /* running */
	static PAUSED = 1;     /* vehicles withdrawn, everything else kept; may resume */
	static ENDING = 2;     /* being removed: vehicles are called in, then it is torn down */
	static GONE = 3;

	id = -1;
	mode = null;           /* mode key: "rail", "road", "air", "water" */
	cargo = -1;            /* main cargo */
	cargos = null;         /* every cargo the vehicles carry */
	src_station = -1;
	dst_station = -1;
	src_key = null;        /* node at the source; null when the source is only a transfer point */
	dst_key = null;        /* node at the destination; null for feeders */
	feeds = -1;            /* id of the line this one feeds, or -1 */
	two_way = false;
	group = -1;
	state = 0;
	born = 0;
	quote = null;          /* the design in use (see economy/econ.nut) */
	fleet_cap = 1;         /* most vehicles this line may have right now */
	ending_since = 0;
	building = false;      /* under construction: periodic checks keep off */
	cache = null;          /* short-lived answers, cleared on change */
	cache_date = 0;

	constructor() {
		cargos = [];
		cache = {};
		born = AIDate.GetCurrentDate();
	}

	/* ---- identity ---- */

	function label() {
		local from = src_key != null ? Atlas.node(src_key).name() : AIBaseStation.GetName(src_station);
		local to = dst_key != null ? Atlas.node(dst_key).name() : "[" + AIBaseStation.GetName(dst_station) + "]";
		return mode + "#" + id + " " + Cargos.label(cargo) + " " + from + (two_way ? " <> " : " > ") + to;
	}

	function active() { return state == 0; }
	function gone() { return state >= 2; }
	function isFeeder() { return feeds != -1; }
	/* A town bus bringing passengers to a bigger station; many special rules skip these. */
	function isShuttle() { return false; }

	function carries(c) {
		foreach (own in cargos) {
			if (own == c) return true;
		}
		return false;
	}

	/* Does this line pick up `c` at the node `key`? */
	function loadsAt(key, c) {
		if (state >= 2 || !carries(c)) return false;
		if (src_key == key) return true;
		return two_way && dst_key == key;
	}

	function stationAt(key) {
		return src_key == key ? src_station : dst_station;
	}

	function fedLine() {
		return feeds == -1 ? null : Lines.get(feeds);
	}

	/* Where the cargo finally ends up. */
	function finalTile() {
		local next = fedLine();
		local guard = 0;
		local current = this;
		while (next != null && guard++ < 8) {
			current = next;
			next = current.fedLine();
		}
		return AIBaseStation.GetLocation(current.dst_station);
	}

	function finalNodeKey() {
		local current = this;
		local guard = 0;
		while (current.feeds != -1 && guard++ < 8) {
			local next = Lines.get(current.feeds);
			if (next == null) break;
			current = next;
		}
		return current.dst_key;
	}

	/* ---- vehicles ---- */

	function vehicles() {
		return AIVehicleList_Group(group);
	}

	/* Vehicles in service (not parked in a depot waiting to be sold). */
	function fleetCount() {
		local list = AIVehicleList_Group(group);
		list.Valuate(AIVehicle.IsStoppedInDepot);
		list.KeepValue(0);
		return list.Count();
	}

	function slotsLeft() {
		return Rules.slotsLeft(Modes.byKey(mode).vehicle_type);
	}

	/*
	 * Order a vehicle home to be sold. The game's command toggles, so a
	 * vehicle already on its way is left alone.
	 */
	function recall(vehicle) {
		if (AIVehicle.IsStoppedInDepot(vehicle)) return;
		if (AIOrder.IsGotoDepotOrder(vehicle, AIOrder.ORDER_CURRENT)
				&& (AIOrder.GetOrderFlags(vehicle, AIOrder.ORDER_CURRENT) & AIOrder.OF_STOP_IN_DEPOT) != 0) return;
		AIVehicle.SendVehicleToDepot(vehicle);
	}

	function recallAll() {
		foreach (vehicle, _ in AIVehicleList_Group(group)) recall(vehicle);
	}

	function sellParked() {
		local sold = 0;
		foreach (vehicle, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.IsStoppedInDepot(vehicle) && AIVehicle.SellVehicle(vehicle)) sold++;
		}
		return sold;
	}

	/* ---- flow: how much cargo there is and how much more the line could take ---- */

	function fresh() {
		if (AIDate.GetCurrentDate() - cache_date > 30) {
			cache = {};
			cache_date = AIDate.GetCurrentDate();
		}
		return cache;
	}

	function touch() {
		cache = {};
		cache_date = AIDate.GetCurrentDate();
	}

	/* Units a month the infrastructure of this line can move. */
	function lineCapacity() {
		if (quote == null) return 0;
		return ("line_capacity" in quote) ? quote.line_capacity : 1000;
	}

	/* Running cost carried by each unit of cargo. */
	function costPerUnit() {
		if (quote == null || !("yearly_units" in quote) || quote.yearly_units <= 0) return 0;
		return quote.running * quote.fleet / quote.yearly_units;
	}

	function transitDays() {
		local own = quote == null ? 30 : quote.cruise_days + quote.load_days;
		local next = fedLine();
		if (next == null || next == this) return own;
		return own + next.transitDays() + (mode == "road" && next.mode == "road" ? 50 : 0);
	}

	/* Cargo a month reaching the source station for this line. */
	function sourceSupply(c) {
		local memo = fresh();
		local slot = "sup" + c;
		if (slot in memo) return memo[slot];
		local total = 0;
		if (src_key != null) {
			local origin = Atlas.node(src_key);
			if (origin.alive()) {
				local made = origin.output(c);
				if (origin.isTown()) {
					local top = origin.townCatch(c, mode);
					if (made > top) made = top;
				}
				total += made;
			}
		}
		foreach (feeder in Lines.feedersInto(src_station)) {
			if (feeder.carries(c)) total += feeder.delivered(c);
		}
		local sharers = Lines.loadingAtStation(src_station, c).len();
		if (sharers < 1) sharers = 1;
		local share = total / sharers + AIStation.GetCargoWaiting(src_station, c) / 8;
		memo[slot] <- share;
		return share;
	}

	/* Cargo a month this line brings to its destination. */
	function delivered(c) {
		if (state != 0) return 0;
		local supply = sourceSupply(c);
		local top = lineCapacity();
		if (supply > top) supply = top;
		if (c == cargo && supply < 50) supply = 50;
		return supply;
	}

	/* Cargo is piling up faster than the line (or what it feeds) takes it away. */
	function saturated(c) {
		local memo = fresh();
		local slot = "sat" + c;
		if (slot in memo) return memo[slot];
		local answer = false;
		local next = fedLine();
		if (next != null && next != this) {
			answer = next.saturated(c);
		} else if (AIStation.IsValidStation(src_station)) {
			if (AIStation.HasCargoRating(src_station, c) && AIStation.GetCargoRating(src_station, c) < 40) {
				answer = true;
			} else {
				local sharers = Lines.loadingAtStation(src_station, c).len();
				if (sharers < 1) sharers = 1;
				local unit = quote == null ? 100 : quote.capacity;
				local bar = Util.clamp(unit * (Econ.goal == Econ.GOAL_CAPITAL ? 3 : 20), 1000, 3000);
				answer = AIStation.GetCargoWaiting(src_station, c) > bar * sharers;
			}
		}
		memo[slot] <- answer;
		return answer;
	}

	/* Units a month that could still be added at the source. */
	function spare(c) {
		if (state != 0) return 0;
		local room = lineCapacity() / 3 - sourceSupply(c);
		return room < 0 ? 0 : room;
	}

	/* Would more of `c` at the source be welcome (and find its way to an acceptor)? */
	function wantsMore(c) {
		local memo = fresh();
		local slot = "more" + c;
		if (slot in memo) return memo[slot];
		local answer = false;
		if (state == 0 && !saturated(c) && spare(c) >= 1 && slotsLeft() > 30) {
			local next = fedLine();
			answer = (next == null || next == this) ? true : next.wantsMore(c);
		}
		memo[slot] <- answer;
		return answer;
	}

	/* ---- life cycle; modes override what they need ---- */

	/* Periodic care: add and remove vehicles, notice trouble. Called about weekly. */
	function tend() {}

	/* Something upstream or downstream changed (a feeder was added, the fed line changed). */
	function networkChanged() {
		touch();
	}

	function pause() {
		if (state != 0) return;
		state = 1;
		touch();
		recallAll();
		Log.info("paused " + label());
	}

	function reopen() {
		if (state != 1) return;
		state = 0;
		touch();
		Log.info("reopened " + label());
	}

	/* Start removing the line: vehicles go home, tearDown() follows when they are sold. */
	function retire(reason = "") {
		if (state >= 2 || building) return;
		Log.info("retiring " + label() + " " + reason);
		state = 2;
		ending_since = AIDate.GetCurrentDate();
		touch();
		recallAll();
	}

	/* Called by tend() of an ending line; true once the line is gone. */
	function finishRetiring() {
		sellParked();
		local left = AIVehicleList_Group(group).Count();
		if (left > 0 && AIDate.GetCurrentDate() - ending_since < 365) {
			recallAll();
			return false;
		}
		local a = src_key != null ? src_key : "S" + src_station;
		local b = dst_key != null ? dst_key : "S" + dst_station;
		Atlas.banPair(a, b, mode, 3650);
		tearDown();
		if (AIGroup.IsValidGroup(group)) AIGroup.DeleteGroup(group);
		state = 3;
		Lines.forget(this);
		return true;
	}

	/* Remove what only this line uses. Modes override. */
	function tearDown() {}

	/* An industry at either end closed. */
	function nodeClosed(key) {
		if (src_key == key && Lines.feedersInto(src_station).len() > 0) {
			src_key = null;
			Lines.reindex();
			touch();
			return;
		}
		retire("(industry closed)");
	}

	function vehicleLost(vehicle) {}

	/* ---- saving ---- */

	function packBase() {
		return {
			id = id, mode = mode, cargo = cargo, cargos = cargos,
			src_station = src_station, dst_station = dst_station,
			src_key = src_key, dst_key = dst_key, feeds = feeds, two_way = two_way,
			group = group, state = state, born = born, quote = quote,
			fleet_cap = fleet_cap, ending_since = ending_since
		};
	}

	function unpackBase(data) {
		id = data.id; mode = data.mode; cargo = data.cargo; cargos = data.cargos;
		src_station = data.src_station; dst_station = data.dst_station;
		src_key = data.src_key; dst_key = data.dst_key; feeds = data.feeds; two_way = data.two_way;
		group = data.group; state = data.state; born = data.born; quote = data.quote;
		fleet_cap = data.fleet_cap; ending_since = data.ending_since;
	}

	/* Modes override to add their own fields: return packBase() extended. */
	function pack() {
		return packBase();
	}
}

Lines <- {
	all = null,            /* id -> Line */
	by_group = null,       /* vehicle group -> Line */
	next_id = 1,
	/*
	 * The index: which lines touch a node, a station, a mode. Null while it
	 * has to be made again. Within an entry the lines keep the order of `all`.
	 * It only depends on which lines exist and on their src_key, dst_key,
	 * src_station, dst_station and mode; whoever changes one of those on an
	 * enrolled line calls reindex(). What else a lookup asks (state, cargo,
	 * direction) is checked on the few lines of an entry when it is asked.
	 */
	by_node = null,        /* node key -> lines with that key at either end */
	by_station = null,     /* station -> lines with that station at either end */
	by_mode = null,        /* mode key -> lines */

	function setup() {
		all = {};
		by_group = {};
		by_node = null;
	}

	/* Have the index made again before its next use. */
	function reindex() {
		by_node = null;
	}

	function makeIndex() {
		local nodes = {};
		local stations = {};
		local modes = {};
		foreach (line in all) {
			local key = line.src_key;
			if (key != null) {
				if (key in nodes) nodes[key].append(line);
				else nodes[key] <- [line];
			}
			local other = line.dst_key;
			if (other != null && other != key) {
				if (other in nodes) nodes[other].append(line);
				else nodes[other] <- [line];
			}
			local station = line.src_station;
			if (station in stations) stations[station].append(line);
			else stations[station] <- [line];
			local far = line.dst_station;
			if (far != station) {
				if (far in stations) stations[far].append(line);
				else stations[far] <- [line];
			}
			local mode = line.mode;
			if (mode in modes) modes[mode].append(line);
			else modes[mode] <- [line];
		}
		by_node = nodes;
		by_station = stations;
		by_mode = modes;
	}

	/* Give a new line its id and vehicle group and file it. */
	function enroll(line) {
		if (line.id == -1) line.id = next_id++;
		else if (line.id >= next_id) next_id = line.id + 1;
		if (line.group == -1 || !AIGroup.IsValidGroup(line.group)) {
			local exec = AIExecMode();
			line.group = AIGroup.CreateGroup(Modes.byKey(line.mode).vehicle_type, AIGroup.GROUP_INVALID);
			local name = line.label();
			if (name.len() > 30) name = name.slice(0, 30);
			AIGroup.SetName(line.group, name);
		}
		all[line.id] <- line;
		by_group[line.group] <- line;
		by_node = null;
		touchAll();
		return line;
	}

	function forget(line) {
		if (line.id in all) delete all[line.id];
		if (line.group in by_group) delete by_group[line.group];
		by_node = null;
		touchAll();
	}

	function touchAll() {
		foreach (line in all) line.touch();
	}

	function get(id) {
		return (id in all) ? all[id] : null;
	}

	function ofVehicle(vehicle) {
		local group = AIVehicle.GetGroupID(vehicle);
		return (group in by_group) ? by_group[group] : null;
	}

	function ofMode(mode) {
		if (by_node == null) makeIndex();
		return (mode in by_mode) ? clone by_mode[mode] : [];
	}

	/* Lines that pick up `cargo` at the node `key`. */
	function loadingAt(key, cargo) {
		if (by_node == null) makeIndex();
		local out = [];
		/* A line without a node at an end answers to no key; asked about "no key", every line has to be looked at. */
		if (key == null) {
			foreach (line in all) {
				if (line.loadsAt(key, cargo)) out.append(line);
			}
			return out;
		}
		if (!(key in by_node)) return out;
		foreach (line in by_node[key]) {
			if (line.loadsAt(key, cargo)) out.append(line);
		}
		return out;
	}

	/* Lines that deliver into the node `key`. */
	function deliveringTo(key) {
		if (by_node == null) makeIndex();
		local out = [];
		if (key == null) {
			foreach (line in all) {
				if (line.state < 2 && line.dst_key == key && line.feeds == -1) out.append(line);
			}
			return out;
		}
		if (!(key in by_node)) return out;
		foreach (line in by_node[key]) {
			if (line.state < 2 && line.dst_key == key && line.feeds == -1) out.append(line);
		}
		return out;
	}

	function loadingAtStation(station, cargo) {
		if (by_node == null) makeIndex();
		local out = [];
		if (!(station in by_station)) return out;
		foreach (line in by_station[station]) {
			if (line.state >= 2 || !line.carries(cargo)) continue;
			if (line.src_station == station || (line.two_way && line.dst_station == station)) out.append(line);
		}
		return out;
	}

	/* Feeders that unload at a station. */
	function feedersInto(station) {
		if (by_node == null) makeIndex();
		local out = [];
		if (!(station in by_station)) return out;
		foreach (line in by_station[station]) {
			if (line.state < 2 && line.feeds != -1 && line.dst_station == station) out.append(line);
		}
		return out;
	}

	function usingStation(station) {
		if (by_node == null) makeIndex();
		local out = [];
		if (!(station in by_station)) return out;
		foreach (line in by_station[station]) {
			if (line.state < 3) out.append(line);
		}
		return out;
	}

	function nodeClosed(key) {
		foreach (line in Util.valuesOf(all)) {
			if (line.src_key == key || line.dst_key == key) line.nodeClosed(key);
		}
	}

	function pack() {
		local out = [];
		foreach (line in all) out.append(line.pack());
		return { next_id = next_id, lines = out };
	}

	function unpack(data) {
		if (data == null) return;
		next_id = data.next_id;
		foreach (record in data.lines) {
			local owner = Modes.byKey(record.mode);
			if (owner == null) continue;
			local line = owner.restore(record);
			if (line == null) continue;
			all[line.id] <- line;
			by_group[line.group] <- line;
		}
		by_node = null;
	}
}
