/*
 * ttddotnut - road/road_line.nut
 * RoadLine: lorries or buses running between two stops. The everyday fleet
 * work is FleetLine's; this class adds what only roads have: telling a queue
 * from a busy line, mending the road when a vehicle reports itself lost, and
 * clearing away stops and depots when the line ends.
 */

class RoadLine extends FleetLine {
	static NEAR = 8;           /* tiles from a stop within which a standing vehicle counts as queuing there */
	static REPAIR_GAP = 60;    /* days between two looks at a lost vehicle */
	static REPAIR_TRIES = 3;   /* failed repairs before the line is given up */
	static WIDEN_PASSES = 52;  /* tend() calls between looks at the town stops (about a year) */
	static WIDEN_FUNDS = 20000;   /* money wanted in reach for that look: upkeep must not wait for cash */
	static GROW_PASSES = 4;    /* tend() calls between looks at the fleet limit (about a month) */
	static GROW_LOADS = 3;     /* vehicle loads left waiting that justify a bigger fleet */

	src_stop = null;           /* built stops, see road_stop.nut */
	dst_stop = null;
	path = null;               /* road tiles the line relies on, in driving order */
	repair = null;             /* [from, to]: a gap in the road waiting to be mended */
	repair_date = 0;
	repair_failures = 0;

	constructor() {
		::FleetLine.constructor();
		mode = "road";
		path = [];
	}

	function orderBase() {
		return AIOrder.OF_NON_STOP_INTERMEDIATE;
	}

	/* ---- queues ---- */

	/* Vehicles of the line that stand still on the road or at a stop. */
	function standing() {
		local out = [];
		local list = AIVehicleList_Group(group);
		list.Valuate(AIVehicle.GetCurrentSpeed);
		list.KeepValue(0);
		foreach (vehicle, _ in list) {
			local doing = AIVehicle.GetState(vehicle);
			if (doing == AIVehicle.VS_RUNNING || doing == AIVehicle.VS_AT_STATION) out.append(vehicle);
		}
		return out;
	}

	/* Do vehicles wait for a full load at this end? */
	function loadsFully(at_source) {
		return at_source || (two_way && full_load_dst);
	}

	/*
	 * Two vehicles standing at the same end (one loading, one waiting for its
	 * turn) mean the stop has all the vehicles it can use. Where vehicles only
	 * unload, the ones in the stop are busy, not waiting, and do not count.
	 */
	function jammed() {
		local src = AIBaseStation.GetLocation(src_station);
		local dst = AIBaseStation.GetLocation(dst_station);
		local at_src = 0;
		local at_dst = 0;
		local elsewhere = 0;
		foreach (vehicle in standing()) {
			local where = AIVehicle.GetLocation(vehicle);
			local stopped = AIVehicle.GetState(vehicle) == AIVehicle.VS_AT_STATION;
			if (AIMap.DistanceManhattan(where, src) <= NEAR) {
				at_src++;
			} else if (AIMap.DistanceManhattan(where, dst) <= NEAR) {
				if (!stopped || loadsFully(false)) at_dst++;
			} else {
				elsewhere++;
			}
		}
		local limit = isShuttle() ? 1 : 2;
		return at_src >= limit || at_dst >= limit || elsewhere >= 2;
	}

	/* Vehicles that stand waiting for their turn (and, where both ends fill up, for cargo). */
	function queuing() {
		local out = [];
		local both = two_way && full_load_dst;
		foreach (vehicle in standing()) {
			if (both || AIVehicle.GetState(vehicle) != AIVehicle.VS_AT_STATION) out.append(vehicle);
		}
		return out;
	}

	/* With little cargo about, vehicles that stand in a queue are surplus: withdraw them. */
	function trimIdle(tight) {
		if (quote == null) return 0;
		local keep = (tight || isShuttle()) ? 1 : 2;
		if (two_way && full_load_dst) keep++;
		local running = fleetCount();
		if (running <= keep) return 0;
		if (waitingAtSource() >= Util.lesser(50, quote.capacity)) return 0;
		local idle = queuing();
		if (idle.len() <= keep) return 0;
		local surplus = isShuttle() ? 1 : idle.len() - keep;
		for (local i = 0; i < surplus; i++) recall(idle[i]);
		fleet_cap = Util.greater(1, Util.lesser(running, fleet_cap) - surplus);
		Log.info(label() + ": " + surplus + " vehicles stood idle and go");
		return surplus;
	}

	/* ---- how many vehicles ---- */

	/*
	 * A new line may grow to what its design asks for. The backlog that
	 * builds up while the first vehicles are under way must not be answered
	 * with a fleet the steady flow cannot feed.
	 */
	function startingCap() {
		return Util.clamp(quote.fleet + 1, 2, Util.greater(2, quote.fleet_max));
	}

	function launch() {
		local started = ::FleetLine.launch();
		if (quote != null) fleet_cap = Util.lesser(fleet_cap, startingCap());
		return started;
	}

	/* The fleet is at its limit, nothing queues and cargo still piles up: allow more. */
	function growCap() {
		if (quote == null || fleet_cap >= quote.fleet_max || fleetCount() < fleet_cap) return;
		if (waitingAtSource() <= GROW_LOADS * quote.capacity || jammed()) return;
		fleet_cap = Util.lesser(quote.fleet_max, fleet_cap + Util.greater(1, fleet_cap / 8));
	}

	/* ---- design ---- */

	function length() {
		return AIMap.DistanceManhattan(AIBaseStation.GetLocation(src_station), AIBaseStation.GetLocation(dst_station));
	}

	/* The best vehicle for the line as it stands today. */
	function redesign() {
		local hints = { built = true };
		local next = fedLine();
		if (next != null) {
			hints.feeder <- true;
			hints.pay_distance <- AIMap.DistanceManhattan(AIBaseStation.GetLocation(src_station), finalTile());
			hints.transit_extra <- next.transitDays();
			hints.onward_cost <- next.costPerUnit();
		}
		return RoadModel.quote(cargo, Util.greater(1, length()), sourceSupply(cargo), two_way, hints);
	}

	/*
	 * Should a two-way line wait for a full load at its far end as well?
	 * While money or vehicle slots are short every trip has to pay both ways.
	 * Once neither is, leaving the far end at once moves more: the bigger
	 * place is not held back to what the smaller one fills.
	 */
	function fillsFarEnd() {
		return Econ.goal == Econ.GOAL_CAPITAL || Modes.crowded(Modes.byKey(mode));
	}

	/* Bring the far-end order in line with fillsFarEnd(); the order list is shared by the fleet. */
	function balanceLoading() {
		if (!two_way || isFeeder()) return;
		local fill = fillsFarEnd();
		if (fill == full_load_dst) return;
		local vehicles = AIVehicleList_Group(group);
		if (vehicles.Count() == 0) return;
		local vehicle = vehicles.Begin();
		local flags = orderBase() | (fill ? AIOrder.OF_FULL_LOAD_ANY : AIOrder.OF_NONE);
		for (local i = 0; i < AIOrder.GetOrderCount(vehicle); i++) {
			if (!AIOrder.IsGotoStationOrder(vehicle, i)) continue;
			if (AIStation.GetStationID(AIOrder.GetOrderDestination(vehicle, i)) != dst_station) continue;
			if (!AIOrder.SetOrderFlags(vehicle, i, flags)) return;
		}
		full_load_dst = fill;
	}

	/* ---- a vehicle cannot find its way ---- */

	/*
	 * "Lost" is also what a vehicle reports in a traffic jam, so the road is
	 * walked first; only a real gap becomes a repair job. One look per line
	 * every couple of months is enough: a cut road makes every vehicle report.
	 */
	function vehicleLost(vehicle) {
		if (state != Line.OPEN || building || repair != null) return;
		local today = AIDate.GetCurrentDate();
		if (today - repair_date < REPAIR_GAP) return;
		repair_date = today;
		local before = RoadNet.select();
		local from = AIVehicle.GetLocation(vehicle);
		local to = heading(vehicle, from);
		if (AIMap.IsValidTile(from) && AIMap.IsValidTile(to) && RoadPath.alongRoads(from, to) == null) {
			repair = [from, to];
			mend();
		}
		RoadNet.restore(before);
	}

	/*
	 * The road tile a vehicle is trying to reach: its depot, or the stop it
	 * uses at the station it is ordered to (the station's own tile may be a
	 * railway platform). -1 when that cannot be told.
	 */
	function heading(vehicle, from) {
		local target = AIOrder.GetOrderDestination(vehicle, AIOrder.ORDER_CURRENT);
		if (!AIMap.IsValidTile(target) || !AITile.IsStationTile(target)) return target;
		local station = AIStation.GetStationID(target);
		if (station == src_station && src_stop != null) return src_stop.stop;
		if (station == dst_station && dst_stop != null) return dst_stop.stop;
		return RoadStops.nearestStop(station, RoadStops.kindFor(cargo), from);
	}

	/*
	 * Rebuild the way across the gap noted in `repair`. A cut road earns
	 * nothing, so this is done at once and the money waited for; a repair that
	 * fails is tried again from tend(), and after several failures the line goes.
	 */
	function mend() {
		repair_date = AIDate.GetCurrentDate();
		Log.info(label() + ": road is cut near " + Grid.text(repair[0]) + ", rebuilding");
		local speed = quote == null ? 0 : AIEngine.GetMaxSpeed(quote.engine);
		local fresh = RoadWorks.connect(repair[0], repair[1], speed);
		if (fresh == null) {
			if (++repair_failures < REPAIR_TRIES) return;
			repair = null;
			retire("(road cut)");
			return;
		}
		repair = null;
		repair_failures = 0;
		RoadNet.claim(fresh);
		path.extend(fresh);
	}

	function mendDue() {
		return repair != null && AIDate.GetCurrentDate() - repair_date >= REPAIR_GAP / 4;
	}

	/* ---- everyday ---- */

	function tend() {
		local before = RoadNet.select();
		::FleetLine.tend();
		if (state == Line.OPEN && mendDue()) mend();
		if (state == Line.OPEN && pass % GROW_PASSES == 2) {
			growCap();
			balanceLoading();
		}
		if (state == Line.OPEN && pass % WIDEN_PASSES == WIDEN_PASSES / 2 && Bank.reach() >= Bank.priced(WIDEN_FUNDS)) widenTowns();
		RoadNet.restore(before);
	}

	/* Spread stop pieces over the towns at the ends so the stations catch more of them. */
	function widenTowns() {
		if (!Cargos.isTownMade(cargo)) return 0;
		local added = 0;
		if (src_key != null && src_stop != null && src_stop.own) added += widenAt(src_key, src_station);
		if (dst_key != null && dst_stop != null && dst_stop.own) added += widenAt(dst_key, dst_station);
		return added;
	}

	function widenAt(key, station) {
		local place = Atlas.node(key);
		if (!place.isTown() || !place.alive()) return 0;
		return TownReach.widen(station, place.id);
	}

	function yearEnd() {
		local noted = results.len();
		::FleetLine.yearEnd();
		if (results.len() == noted || quote == null || results.len() == 0) return;
		Log.info(label() + ": year result " + results.top() + " with " + fleetCount() + " vehicles (design: "
			+ quote.income + " with " + quote.fleet + ")");
	}

	/* ---- the end ---- */

	function usesStop(tile) {
		return (src_stop != null && src_stop.stop == tile) || (dst_stop != null && dst_stop.stop == tile);
	}

	/* Does another line still use this stop (or, for a station of our own, the station)? */
	function stopShared(record) {
		foreach (other in Lines.usingStation(record.station)) {
			if (other == this) continue;
			if (record.own) return true;
			if (other.mode == "road" && other.usesStop(record.stop)) return true;
		}
		return false;
	}

	function depotShared(depot) {
		foreach (other in Lines.ofMode("road")) {
			if (other != this && !other.gone() && (other.src_depot == depot || other.dst_depot == depot)) return true;
		}
		return false;
	}

	function removeDepot(depot) {
		if (depot == -1 || depotShared(depot)) return;
		if (!AIRoad.IsRoadDepotTile(depot) || !RoadNet.mine(depot)) return;
		Act.patient(function():(depot) { return AIRoad.RemoveRoadDepot(depot); });
	}

	function tearDown() {
		local before = RoadNet.select();
		if (src_stop != null && !stopShared(src_stop)) RoadStops.remove(src_stop);
		if (dst_stop != null && !stopShared(dst_stop)) RoadStops.remove(dst_stop);
		removeDepot(src_depot);
		if (dst_depot != src_depot) removeDepot(dst_depot);
		local idle = RoadNet.release(path);
		if (Rules.infra_upkeep) RoadNet.dismantle(idle);
		RoadNet.restore(before);
	}

	/* ---- saving ---- */

	function pack() {
		local data = packFleet();
		data.src_stop <- src_stop;
		data.dst_stop <- dst_stop;
		data.path <- path;
		data.repair <- repair;
		data.repair_date <- repair_date;
		data.repair_failures <- repair_failures;
		data.shuttle <- isShuttle();
		return data;
	}

	function unpackRoad(data) {
		unpackFleet(data);
		src_stop = data.src_stop;
		dst_stop = data.dst_stop;
		path = data.path;
		repair = data.repair;
		repair_date = data.repair_date;
		repair_failures = data.repair_failures;
	}
}
