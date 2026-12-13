/*
 * ttddotnut - road/road_net.nut
 * Which road tiles the company's road lines rely on, counted per tile, so a
 * shared stretch is only given up when its last user is gone, and so stops
 * are not dropped onto a busy trunk road.
 */

RoadNet <- {
	road_type = 0,         /* the road type everything is built with */
	users = null,          /* tile -> number of lines (and stops) relying on it */

	function setup() {
		users = {};
		road_type = AIRoad.ROADTYPE_ROAD;
		local types = AIRoadTypeList(AIRoad.ROADTRAMTYPES_ROAD);
		if (!types.HasItem(road_type) && types.Count() > 0) road_type = types.Begin();
	}

	/* Make our road type the current one; the previous one is returned for restore(). */
	function select() {
		local before = AIRoad.GetCurrentRoadType();
		AIRoad.SetCurrentRoadType(road_type);
		return before;
	}

	function restore(before) {
		if (AIRoad.IsRoadTypeAvailable(before)) AIRoad.SetCurrentRoadType(before);
	}

	function claim(tiles) {
		foreach (tile in tiles) {
			if (tile in users) users[tile]++;
			else users[tile] <- 1;
		}
	}

	/* Give tiles up; returns those nobody relies on any more, in the given order. */
	function release(tiles) {
		local idle = [];
		foreach (tile in tiles) {
			if (!(tile in users)) continue;
			if (--users[tile] > 0) continue;
			delete users[tile];
			idle.append(tile);
		}
		return idle;
	}

	function busy(tile) {
		return tile in users;
	}

	function mine(tile) {
		return AICompany.IsMine(AITile.GetOwner(tile));
	}

	/*
	 * Take our own road off tiles nobody uses any more. `tiles` are in path
	 * order; only stretches between two neighbouring idle tiles are removed.
	 */
	function dismantle(tiles) {
		for (local i = 0; i + 1 < tiles.len(); i++) {
			local a = tiles[i];
			local b = tiles[i + 1];
			if (!mine(a) || !mine(b)) continue;
			if (AIMap.DistanceManhattan(a, b) != 1) {
				removeSpan(a);
				continue;
			}
			if (AIRoad.IsRoadTile(a) && AIRoad.IsRoadTile(b) && !AITile.IsStationTile(a) && !AITile.IsStationTile(b)) {
				Act.patient(function():(a, b) { return AIRoad.RemoveRoad(a, b); });
			}
		}
	}

	function removeSpan(head) {
		if (AIBridge.IsBridgeTile(head)) {
			Act.patient(function():(head) { return AIBridge.RemoveBridge(head); });
		} else if (AITunnel.IsTunnelTile(head)) {
			Act.patient(function():(head) { return AITunnel.RemoveTunnel(head); });
		}
	}

	function pack() {
		local tiles = [];
		local counts = [];
		foreach (tile, count in users) {
			tiles.append(tile);
			counts.append(count);
		}
		return { tiles = tiles, counts = counts };
	}

	function unpack(data) {
		users = {};
		if (data == null) return;
		foreach (index, tile in data.tiles) users[tile] <- data.counts[index];
	}
}
