/*
 * ttddotnut - road/town_shuttle.nut
 * Town shuttles: a bus or two running inside a town, from a stop in a part
 * the big station does not reach to a bus stop that belongs to that station.
 * The passengers travel on with the line that calls there; the extra stop
 * that is served every few days lifts the company's standing with the town
 * and makes the town grow faster.
 *
 * ShuttleLine  - the line class; an ordinary road feeder with a tiny fleet.
 * TownShuttles - decides once a year which stations get one and builds it,
 *                completely or not at all.
 */

class ShuttleLine extends RoadLine {
	static MOST = 2;           /* buses a shuttle may run */

	function isShuttle() {
		return true;
	}

	function startingCap() {
		return MOST;
	}

	/* A shuttle stays small however much its stop collects. */
	function tend() {
		::RoadLine.tend();
		if (fleet_cap > MOST) fleet_cap = MOST;
	}
}

TownShuttles <- {
	GAP = 6,               /* tiles between the big station and the shuttle's stop, at least */
	MIN_HOUSES = 8,        /* houses the stop must reach */
	MIN_PEOPLE = 1000,     /* smaller towns are covered by the station as it is */
	PER_YEAR = 3,          /* shuttles started in one yearly review */
	RETRY_DAYS = 1400,     /* before a station that got none is looked at again */

	tried = null,          /* Memo: stations looked at lately */

	function setup() {
		tried = Memo();
	}

	/* Money for extras: plenty in hand and a healthy income, and prices that stay put. */
	function affordable() {
		if (Rules.inflation) return false;
		if (!Modes.roomForFeeder(RoadMode) || Rules.slotsLeft(AIVehicle.VT_ROAD) <= 50) return false;
		if (Director.rich()) return true;
		return Bank.reach() >= Bank.priced(200000) && Bank.earns(50000);
	}

	/* Passenger lines of the other modes get shuttles; road lines widen their stops instead. */
	function wanted(line) {
		return line.active() && !line.isShuttle() && !line.isFeeder()
			&& line.mode != "road" && line.cargo == Cargos.passengers;
	}

	function served(station) {
		foreach (feeder in Lines.feedersInto(station)) {
			if (feeder.isShuttle()) return true;
		}
		return false;
	}

	/* [station, town id] for each end of a line that lies in a town big enough. */
	function townEnds(line) {
		local ends = [];
		foreach (pair in [[line.src_key, line.src_station], [line.dst_key, line.dst_station]]) {
			if (pair[0] == null) continue;
			local place = Atlas.node(pair[0]);
			if (!place.isTown() || !place.alive() || place.population() < MIN_PEOPLE) continue;
			ends.append([pair[1], place.id]);
		}
		return ends;
	}

	/* The yearly look: give shuttles to stations that lack one while money allows. */
	function review() {
		if (Cargos.passengers == -1 || !affordable()) return;
		local started = 0;
		foreach (line in Util.valuesOf(Lines.all)) {
			if (!wanted(line)) continue;
			foreach (end in townEnds(line)) {
				if (started >= PER_YEAR) return;
				if (served(end[0]) || tried.has(end[0])) continue;
				tried.remember(end[0], RETRY_DAYS);
				if (build(line, end[0], end[1]) != null) started++;
			}
		}
	}

	/* ---- building one ---- */

	function build(trunk, station, town) {
		local before = RoadNet.select();
		local line = raise(trunk, station, town);
		RoadNet.restore(before);
		if (line != null) Log.info("shuttle " + line.label() + " started");
		return line;
	}

	function abandon(job) {
		RoadNet.release(job.claimed);
		Act.abort(job.journal);
		return null;
	}

	/* A street stop among houses the station does not reach. */
	function pickupSite(station, town) {
		local test = AITestMode();
		local kind = AIRoad.ROADVEHTYPE_BUS;
		local spots = Grid.aroundList(AITown.GetLocation(town), RoadStops.townRadius(town) + 2);
		spots.Valuate(AIRoad.IsRoadTile);
		spots.KeepValue(1);
		spots.Valuate(AITile.IsStationTile);
		spots.KeepValue(0);
		foreach (tile, _ in AITileList_StationType(station, AIStation.STATION_ANY)) TownReach.clearAround(spots, tile, GAP);
		spots.Valuate(AITile.GetCargoProduction, Cargos.passengers, 1, 1, RoadStops.reach(kind));
		spots.KeepAboveValue(MIN_HOUSES - 1);
		spots.Sort(AIList.SORT_BY_VALUE, false);
		local site = RoadStops.firstStreet(spots, kind, AIStation.STATION_NEW);
		return site;
	}

	/* The design: a short feeder whose passengers are paid for over the trunk's distance. */
	function design(trunk, town, distance) {
		local supply = Util.greater(30, AITown.GetLastMonthProduction(town, Cargos.passengers) / 4);
		local hints = { feeder = true, built = true, transit_extra = trunk.transitDays(), onward_cost = trunk.costPerUnit() };
		if (trunk.quote != null) hints.pay_distance <- trunk.quote.distance;
		return RoadModel.quote(Cargos.passengers, Util.greater(1, distance), supply, false, hints);
	}

	/*
	 * Where the shuttle unloads: a bus stop the station already has, else one
	 * built for it now. Returns [tile, record of the stop built or null], or
	 * null when the station has no room.
	 */
	function dropPoint(station, from, job) {
		local tile = RoadStops.nearestStop(station, AIRoad.ROADVEHTYPE_BUS, from);
		if (tile != -1) return [tile, null];
		local site = RoadStops.findJoined(station, Cargos.passengers, from, true);
		if (site == null) return null;
		local record = RoadBuild.buildStop(site, job);
		if (record == null) return null;
		return [record.stop, record];
	}

	function raise(trunk, station, town) {
		local pick = pickupSite(station, town);
		if (pick == null) return null;
		local job = RoadBuild.open();
		local load = RoadBuild.buildStop(pick, job);
		if (load == null) return abandon(job);
		local drop = dropPoint(station, load.stop, job);
		if (drop == null) return abandon(job);
		local q = design(trunk, town, AIMap.DistanceManhattan(load.stop, drop[0]));
		if (q == null) return abandon(job);
		local path = RoadWorks.connect(load.stop, drop[0], AIEngine.GetMaxSpeed(q.engine));
		if (path == null) return abandon(job);
		RoadNet.claim(path);
		job.claimed.extend(path);
		local depot = RoadWorks.depotNear(path, true, job.journal);
		if (depot == -1) return abandon(job);

		local line = describe(trunk, station, load, drop[1]);
		line.path = path;
		line.src_depot = depot;
		line.quote = q;
		Lines.enroll(line);
		Act.commit(job.journal);
		line.launch();
		return line;
	}

	function describe(trunk, station, load, drop) {
		local line = ShuttleLine();
		line.cargo = Cargos.passengers;
		line.cargos = [Cargos.passengers];
		line.src_station = load.station;
		line.dst_station = station;
		line.feeds = trunk.id;
		line.src_stop = load;
		line.dst_stop = drop;
		line.visit_depots = false;
		line.service_stops = true;
		line.design_date = AIDate.GetCurrentDate();
		return line;
	}

	function pack() {
		return tried.pack();
	}

	function unpack(data) {
		tried.unpack(data);
	}
}
