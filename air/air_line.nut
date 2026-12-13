/*
 * ttddotnut - air/air_line.nut
 * AirLine: aircraft shuttling between two airports. The hangars serve as
 * depots. Aircraft find their own way and service themselves, so there are
 * no depot orders.
 *
 * On a two-way line the aircraft wait for a full load at both ends (wait_src
 * and full_load_dst). When cargo piles up at one end while aircraft stand
 * waiting at the other, the ends are not evenly matched: then only the
 * stronger end holds aircraft back and the weaker one gives what it has.
 */

class AirLine extends FleetLine {
	wait_src = true;       /* aircraft wait for a full load at the source */
	idle_strikes = 0;      /* checks in a row that found aircraft standing around */
	paused_since = 0;      /* when the line was first seen paused; 0 while it runs */

	constructor() {
		::FleetLine.constructor();
		mode = "air";
		service_stops = false;
	}

	/* ---- orders ---- */

	/*
	 * Cargo piling up at one end while the other has none to spare: stop
	 * waiting at the starved end. Cargo piling up where aircraft do not wait:
	 * the ends have evened out, wait at both again.
	 */
	function rebalance() {
		if (!two_way || quote == null) return;
		local unit = quote.capacity;
		local near = AIStation.GetCargoWaiting(src_station, cargo);
		local far = AIStation.GetCargoWaiting(dst_station, cargo);
		local before = [wait_src, full_load_dst];
		if (wait_src && full_load_dst) {
			if (near > 2 * unit && far * 2 < unit) full_load_dst = false;
			else if (far > 2 * unit && near * 2 < unit) wait_src = false;
		} else if ((wait_src ? far : near) > 2 * unit) {
			wait_src = true;
			full_load_dst = true;
		}
		if (before[0] != wait_src || before[1] != full_load_dst) rewriteOrders();
	}

	/* Order flags for the call at the source (true) or the destination. */
	function flagsAt(at_source) {
		if (!two_way) return at_source ? AIOrder.OF_FULL_LOAD_ANY : (AIOrder.OF_UNLOAD | AIOrder.OF_NO_LOAD);
		local waits = at_source ? wait_src : full_load_dst;
		return waits ? AIOrder.OF_FULL_LOAD_ANY : AIOrder.OF_NONE;
	}

	function writeOrders(vehicle) {
		if (!AIOrder.AppendOrder(vehicle, Airports.fieldOf(src_station), flagsAt(true))) return false;
		return AIOrder.AppendOrder(vehicle, Airports.fieldOf(dst_station), flagsAt(false));
	}

	/* Bring the orders (shared by the whole fleet) in line with the waiting rule. */
	function rewriteOrders() {
		foreach (vehicle, _ in AIVehicleList_Group(group)) {
			if (AIOrder.GetOrderCount(vehicle) != 2) continue;
			AIOrder.SetOrderFlags(vehicle, 0, flagsAt(true));
			AIOrder.SetOrderFlags(vehicle, 1, flagsAt(false));
			return;
		}
	}

	/* ---- the fleet ---- */

	function tend() {
		::FleetLine.tend();
		if (state == Line.OPEN && !building && pass % 8 == 0) rebalance();
		giveUpIfIdle();
	}

	/* A line that stays paused for a year holds two airports for nothing: remove it. */
	function giveUpIfIdle() {
		if (state != Line.PAUSED) {
			paused_since = 0;
			return;
		}
		local today = AIDate.GetCurrentDate();
		if (paused_since == 0) paused_since = today;
		else if (today - paused_since > 365) retire("(a year without a taker)");
	}

	/* Cargo waiting where aircraft are held for it: the measure for adding aircraft. */
	function waitingAtSource() {
		local near = AIStation.GetCargoWaiting(src_station, cargo);
		if (!two_way) return near;
		local far = AIStation.GetCargoWaiting(dst_station, cargo);
		if (wait_src && full_load_dst) return Util.lesser(near, far);
		return wait_src ? near : far;
	}

	/* Is one of our aircraft standing at the station? */
	function standingAt(station) {
		foreach (vehicle, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.GetState(vehicle) != AIVehicle.VS_AT_STATION) continue;
			if (AIStation.GetStationID(AIVehicle.GetLocation(vehicle)) == station) return true;
		}
		return false;
	}

	/*
	 * No more aircraft while one of ours is being held for a load (what waits
	 * there is spoken for), an airport's terminals are taken or arrivals
	 * stack up.
	 */
	function jammed() {
		if (wait_src && standingAt(src_station)) return true;
		if (two_way && full_load_dst && standingAt(dst_station)) return true;
		return Airports.crowded(src_station) || Airports.crowded(dst_station);
	}

	/*
	 * The aircraft to spare at a station: two or more of ours stand there and
	 * there is next to nothing to load. Returns the emptiest, or -1.
	 */
	function spareAt(station) {
		if (quote == null || AIStation.GetCargoWaiting(station, cargo) * 2 >= quote.capacity) return -1;
		local standing = 0;
		local emptiest = -1;
		local least = 0;
		foreach (vehicle, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.GetState(vehicle) != AIVehicle.VS_AT_STATION) continue;
			if (AIStation.GetStationID(AIVehicle.GetLocation(vehicle)) != station) continue;
			local load = AIVehicle.GetCargoLoad(vehicle, cargo);
			if (emptiest == -1 || load < least) {
				emptiest = vehicle;
				least = load;
			}
			standing++;
		}
		return standing >= 2 ? emptiest : -1;
	}

	/*
	 * Withdraw an aircraft when the line has more than its cargo fills. One
	 * sighting can be chance, so it takes two checks in a row - unless every
	 * terminal there is taken and arrivals have to circle, or vehicle slots
	 * are scarce. A recalled aircraft flies to a hangar and is sold there.
	 */
	function trimIdle(tight) {
		local least = two_way ? 2 : 1;
		local running = fleetCount();
		local station = src_station;
		local spare = -1;
		if (running > least && wait_src) spare = spareAt(src_station);
		if (running > least && spare == -1 && two_way && full_load_dst) {
			station = dst_station;
			spare = spareAt(dst_station);
		}
		if (spare == -1) {
			idle_strikes = 0;
			return 0;
		}
		idle_strikes++;
		if (idle_strikes < 2 && !tight && !Airports.blocked(station)) return 0;
		idle_strikes = 0;
		recall(spare);
		fleet_cap = Util.greater(least, Util.lesser(fleet_cap, running) - 1);
		return 1;
	}

	/* Cargo a month the airport at one end collects for this line. */
	function supplyAt(key, station) {
		if (key == null) return sourceSupply(cargo);
		local node = Atlas.node(key);
		local made = node.output(cargo);
		if (node.isTown() && Cargos.isTownMade(cargo)) made = made * Airports.catchShare(station, node.id, cargo) / 100;
		return made / Util.greater(1, Lines.loadingAtStation(station, cargo).len());
	}

	/*
	 * The best aircraft for the two airports as they are, sharing them with the
	 * other lines there. Changing the model means a whole new fleet, so the one
	 * in use stays unless another earns a good deal more.
	 */
	function redesign() {
		local near = Airports.typeOf(src_station);
		local far = Airports.typeOf(dst_station);
		if (near == null || far == null) return null;
		local from = Airports.fieldOf(src_station);
		local to = Airports.fieldOf(dst_station);
		local sharers = Util.greater(Airports.usersOf(src_station).len(), Airports.usersOf(dst_station).len());
		local hints = {
			types = [Airports.lesser(near, far)],
			sharers = Util.greater(1, sharers),
			flight = Airports.flightFactor(from, to),
			min_reach = AIOrder.GetOrderDistance(AIVehicle.VT_AIR, from, to),
			existing = true,
			own_fleet = fleetCount()
		};
		local supply = supplyAt(src_key, src_station);
		if (two_way) supply = Util.lesser(supply, supplyAt(dst_key, dst_station));
		supply = Util.greater(10, supply);
		local distance = AIMap.DistanceManhattan(from, to);
		local better = AirModel.quote(cargo, distance, supply, two_way, hints);
		if (better != null && quote != null && better.engine != quote.engine && AIEngine.IsBuildable(quote.engine)) {
			hints.engine <- quote.engine;
			local same = AirModel.quote(cargo, distance, supply, two_way, hints);
			if (same != null && better.income * 4 < same.income * 5) better = same;
		}
		if (better != null && fleet_cap > better.fleet_max) fleet_cap = better.fleet_max;
		return better;
	}

	/* Year's end: besides the books, aircraft near the end of their life are replaced. */
	function yearEnd() {
		::FleetLine.yearEnd();
		if (state != Line.OPEN || Rules.breakdowns == 0) return;
		foreach (vehicle, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.GetAgeLeft(vehicle) < 600) recall(vehicle);
		}
	}

	/* An airport goes when no other line flies there. */
	function tearDown() {
		foreach (station in [src_station, dst_station]) {
			local shared = false;
			foreach (line in Lines.usingStation(station)) {
				if (line != this) shared = true;
			}
			if (!shared) Airports.remove(station);
		}
	}

	function pack() {
		local data = packFleet();
		data.wait_src <- wait_src;
		return data;
	}

	function unpack(data) {
		unpackFleet(data);
		if ("wait_src" in data) wait_src = data.wait_src;
	}
}
