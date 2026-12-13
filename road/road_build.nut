/*
 * ttddotnut - road/road_build.nut
 * Building a road line for a plan: the two stops, the road between them, the
 * depots, then the line itself with its first vehicles.
 */

RoadBuild <- {
	MIN_LENGTH = 8,        /* stops closer than this are not worth vehicles */
	DROP_USERS = 2,        /* feeders that may share one unloading stop */

	function build(plan) {
		local before = RoadNet.select();
		local line = raise(plan);
		RoadNet.restore(before);
		return line;
	}

	/* A construction in progress: the undo log and the road tiles claimed so far. */
	function open() {
		return { journal = Act.begin(), claimed = [] };
	}

	/* Give up: undo what the job built and say why. The error that caused it stays readable. */
	function fail(plan, job, reason) {
		local cause = Act.last_error;
		if (job != null) {
			RoadNet.release(job.claimed);
			Act.abort(job.journal);
		}
		Act.last_error = cause;
		plan.failure = cause == AIError.ERR_NOT_ENOUGH_CASH ? "money" : reason;
		return null;
	}

	function buildStop(site, job) {
		local record = RoadStops.build(site, job.journal);
		if (record != null) job.claimed.extend(record.tiles);
		return record;
	}

	/* An unloading stop at the fed station that another road feeder built and that has room. */
	function sharedDrop(station, cargo) {
		local kind = RoadStops.kindFor(cargo);
		local users = {};
		local records = {};
		foreach (line in Lines.feedersInto(station)) {
			if (line.mode != "road" || line.dst_stop == null || line.dst_stop.own) continue;
			if (RoadStops.kindFor(line.cargo) != kind) continue;
			local tile = line.dst_stop.stop;
			users[tile] <- (tile in users ? users[tile] : 0) + 1;
			records[tile] <- line.dst_stop;
		}
		foreach (tile, count in users) {
			if (count < DROP_USERS && AIRoad.IsDriveThroughRoadStationTile(tile)) return records[tile];
		}
		return null;
	}

	/*
	 * Where the two stops go: { drop, drop_site, load_site }. `drop` is a
	 * built stop the line can share, else `drop_site` is where to build one.
	 * Where the cargo goes is settled first; the loading stop then faces it.
	 * Null with plan.failure set when an end has no place.
	 */
	function chooseSites(plan) {
		local feeder = plan.kind == "feeder";
		local from = plan.src.tile();
		local drop = feeder ? sharedDrop(plan.station, plan.cargo) : null;
		local drop_site = null;
		if (drop == null) {
			drop_site = feeder ? RoadStops.findJoined(plan.station, plan.cargo, from)
				: RoadStops.findAt(plan.dst, plan.cargo, plan.two_way, true, from);
			if (drop_site == null) return fail(plan, null, "site_dst");
			Land.hold(drop_site.tiles);
		}
		local drop_tile = drop != null ? drop.stop : drop_site.stop;
		local load_site = RoadStops.findAt(plan.src, plan.cargo, true, plan.two_way, drop_tile);
		if (drop_site != null) Land.release(drop_site.tiles);
		if (load_site == null) return fail(plan, null, "site_src");
		if (AIMap.DistanceManhattan(load_site.stop, drop_tile) < MIN_LENGTH) return fail(plan, null, "other");
		return { drop = drop, drop_site = drop_site, load_site = load_site };
	}

	function raise(plan) {
		local feeder = plan.kind == "feeder";
		local sites = chooseSites(plan);
		if (sites == null) return null;

		local job = open();
		local drop = sites.drop != null ? sites.drop : buildStop(sites.drop_site, job);
		if (drop == null || (feeder && drop.station != plan.station)) return fail(plan, job, "site_dst");
		local load = buildStop(sites.load_site, job);
		if (load == null) return fail(plan, job, "site_src");

		local path = RoadWorks.connect(load.stop, drop.stop, AIEngine.GetMaxSpeed(plan.quote.engine));
		if (path == null) return fail(plan, job, "path");
		RoadNet.claim(path);
		job.claimed.extend(path);

		local src_depot = RoadWorks.depotNear(path, true, job.journal);
		if (src_depot == -1) return fail(plan, job, "other");
		local dst_depot = RoadWorks.depot(RoadWorks.depotFronts(path, false), job.journal);

		local line = describe(plan, load, drop);
		line.path = path;
		line.src_depot = src_depot;
		line.dst_depot = dst_depot;
		Lines.enroll(line);
		Act.commit(job.journal);
		Log.info("road of " + RoadPath.length(path) + " tiles for " + line.quote.distance + " apart, stops "
			+ (load.ring ? "ring" : "street") + " and " + (drop.ring ? "ring" : "street"));
		line.launch();
		line.widenTowns();
		return line;
	}

	/* The line object for a plan and its two built stops. */
	function describe(plan, load, drop) {
		local feeder = plan.kind == "feeder";
		local line = RoadLine();
		line.cargo = plan.cargo;
		line.cargos = [plan.cargo];
		line.src_station = load.station;
		line.dst_station = drop.station;
		line.src_key = plan.src.key;
		line.dst_key = feeder ? null : plan.dst.key;
		line.feeds = feeder ? plan.into : -1;
		line.two_way = plan.two_way;
		line.src_stop = load;
		line.dst_stop = drop;
		line.visit_depots = Rules.breakdowns > 0;
		line.service_stops = false;
		line.full_load_dst = plan.two_way && line.fillsFarEnd();
		line.design_date = AIDate.GetCurrentDate();
		line.quote = fitQuote(plan, load.stop, drop.stop);
		return line;
	}

	/* What the place is expected to give once it is served; a feeder keeps to what its trunk has room for. */
	function expectedSupply(plan) {
		if (plan.kind == "feeder") return plan.supply;
		local supply = plan.src.prospect(plan.cargo, "road");
		if (plan.two_way) supply = Util.lesser(supply, plan.dst.prospect(plan.cargo, "road"));
		return Util.greater(plan.supply, supply);
	}

	/* The plan's design, re-sized for where the stops really are and for the supply to come. */
	function fitQuote(plan, load_tile, drop_tile) {
		local q = clone plan.quote;
		local planned = q.distance;
		q.distance = AIMap.DistanceManhattan(load_tile, drop_tile);
		q.pay_distance = Util.greater(1, q.pay_distance + q.distance - planned);
		q.supply = expectedSupply(plan);
		q.built <- true;
		RoadModel.resize(q);
		return q;
	}
}
