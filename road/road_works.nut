/*
 * ttddotnut - road/road_works.nut
 * Turning a planned path into road, bridges and tunnels, and placing depots
 * beside a road.
 */

RoadWorks <- {
	REPLANS = 4,           /* how often a path may be planned again around a piece that failed */
	DEPOT_REACH = 16,      /* how far along the road from a stop its depot may be */
	DEPOT_WALK = 80,       /* road tiles around a stop searched when the path offers no depot site */

	/* Build one stretch of road; road that is there already counts as built. */
	function road(a, b) {
		if (Act.build(function():(a, b) { return AIRoad.BuildRoad(a, b); })) return true;
		return Act.last_error == AIError.ERR_ALREADY_BUILT;
	}

	function spanExists(a, b) {
		if (AIBridge.IsBridgeTile(a)) return AIBridge.GetOtherBridgeEnd(a) == b;
		if (AITunnel.IsTunnelTile(a)) return AITunnel.GetOtherTunnelEnd(a) == b;
		return false;
	}

	/* Bridge the gap from a to b, or tunnel through when a faces a hillside. */
	function span(a, b, speed) {
		if (spanExists(a, b)) return true;
		local beyond = Grid.ahead(a, Grid.headingTo(a, b));
		Log.debug("spanning " + Grid.text(a) + " to " + Grid.text(b));
		if (AITile.IsWaterTile(beyond) || AIRail.IsRailTile(beyond)) {
			local kind = RoadPath.bridgeKind(AIMap.DistanceManhattan(a, b) + 1, speed);
			if (kind == -1) return false;
			return Act.build(function():(kind, a, b) { return AIBridge.BuildBridge(AIVehicle.VT_ROAD, kind, a, b); });
		}
		return Act.build(function():(a) { return AITunnel.BuildTunnel(AIVehicle.VT_ROAD, a); });
	}

	/* Index of the last tile of the straight run of single steps that starts at `first`. */
	function runEnd(path, first) {
		local stride = path[first + 1] - path[first];
		local last = first + 1;
		while (last + 1 < path.len() && path[last + 1] - path[last] == stride) last++;
		return last;
	}

	function joined(path, first, last) {
		for (local i = first; i < last; i++) {
			if (!AIRoad.AreRoadTilesConnected(path[i], path[i + 1])) return false;
		}
		return true;
	}

	/* Lay a run piece by piece; returns the tile that could not be reached, or -1. */
	function layPieces(path, first, last) {
		for (local i = first; i < last; i++) {
			if (AIRoad.AreRoadTilesConnected(path[i], path[i + 1])) continue;
			if (!road(path[i], path[i + 1])) return path[i + 1];
		}
		return -1;
	}

	/*
	 * Make a path drivable. Bridges and tunnels go first so their approaches
	 * join them cleanly, then the road in straight runs. Returns -1 when all
	 * of it is there, else the tile where it went wrong.
	 */
	function lay(path, speed) {
		local exec = AIExecMode();
		for (local i = 0; i + 1 < path.len(); i++) {
			if (AIMap.DistanceManhattan(path[i], path[i + 1]) == 1) continue;
			if (!span(path[i], path[i + 1], speed)) return path[i];
		}
		local i = 0;
		while (i + 1 < path.len()) {
			if (AIMap.DistanceManhattan(path[i], path[i + 1]) != 1) {
				i++;
				continue;
			}
			local last = runEnd(path, i);
			if (!joined(path, i, last) && !(road(path[i], path[last]) && joined(path, i, last))) {
				local stuck = layPieces(path, i, last);
				if (stuck != -1) return stuck;
			}
			i = last;
			Duty.pulse();
		}
		return -1;
	}

	/*
	 * Join two tiles by road: use what exists when that is direct enough,
	 * otherwise plan and build, planning again around pieces that fail.
	 * Returns the path (tiles in driving order) or null.
	 */
	function connect(from, to, speed) {
		local existing = RoadPath.alongRoads(from, to);
		if (existing != null && RoadPath.direct(existing)) return existing;
		local barred = {};
		for (local round = 0; round < REPLANS; round++) {
			local path = RoadPath.plan(from, to, speed, barred);
			if (path == null || !RoadPath.direct(path)) return null;
			local stuck = lay(path, speed);
			if (stuck == -1) return path;
			if (Act.last_error == AIError.ERR_NOT_ENOUGH_CASH || stuck == from || stuck == to) return null;
			Log.debug("road blocked at " + Grid.text(stuck) + ": " + Act.errorText());
			barred[stuck] <- true;
		}
		return null;
	}

	/* ---- depots ---- */

	function frontable(tile) {
		return AIRoad.IsRoadTile(tile) && !AITile.IsStationTile(tile)
			&& !AIBridge.IsBridgeTile(tile) && !AITunnel.IsTunnelTile(tile);
	}

	/* Road tiles near one end of a path that a depot may open onto, best first. */
	function depotFronts(path, from_start) {
		local fronts = [];
		local count = Util.lesser(DEPOT_REACH, path.len() - 1);
		for (local n = 2; n <= count; n++) fronts.append(from_start ? path[n] : path[path.len() - 1 - n]);
		if (path.len() > 1) fronts.append(from_start ? path[1] : path[path.len() - 2]);
		return fronts;
	}

	/* Road tiles that can be driven to from `start`, nearest first, at most `most` of them. */
	function streetsNear(start, most) {
		local found = [start];
		local seen = {};
		seen[start] <- true;
		for (local i = 0; i < found.len() && found.len() < most; i++) {
			for (local heading = 0; heading < 4; heading++) {
				local next = Grid.ahead(found[i], heading);
				if (next == -1 || next in seen || !AIRoad.AreRoadTilesConnected(found[i], next)) continue;
				seen[next] <- true;
				found.append(next);
			}
		}
		return found;
	}

	function ownDepotAt(site, front) {
		return AIRoad.IsRoadDepotTile(site) && RoadNet.mine(site) && AIRoad.GetRoadDepotFrontTile(site) == front;
	}

	function depotFits(site, front) {
		if (!Land.free(site)) return false;
		if (!Act.feasible(function():(site, front) { return AIRoad.BuildRoadDepot(site, front); })) return false;
		return Act.feasible(function():(site, front) { return AIRoad.BuildRoad(front, site); });
	}

	function raiseDepot(site, front) {
		if (!Act.build(function():(site, front) { return AIRoad.BuildRoadDepot(site, front); })) return false;
		if (!AIRoad.AreRoadTilesConnected(front, site)) road(front, site);
		if (AIRoad.AreRoadTilesConnected(front, site)) return true;
		Act.patient(function():(site) { return AITile.DemolishTile(site); });
		return false;
	}

	/*
	 * A depot for vehicles starting at one end of a path: beside the path near
	 * that end, else anywhere on the roads around it. Returns its tile or -1.
	 */
	function depotNear(path, from_start, journal) {
		local site = depot(depotFronts(path, from_start), journal);
		if (site != -1) return site;
		local stop = from_start ? path[0] : path[path.len() - 1];
		return depot(streetsNear(stop, DEPOT_WALK), journal);
	}

	/*
	 * A depot opening onto one of `fronts`: one of ours that is there already,
	 * or a new one on free land beside the road. Returns its tile or -1.
	 */
	function depot(fronts, journal) {
		local exec = AIExecMode();
		foreach (front in fronts) {
			if (!frontable(front)) continue;
			for (local heading = 0; heading < 4; heading++) {
				local site = Grid.ahead(front, heading);
				if (site == -1) continue;
				if (ownDepotAt(site, front)) return site;
				if (!depotFits(site, front) || !raiseDepot(site, front)) continue;
				journal.tile(site);
				return site;
			}
		}
		return -1;
	}
}
