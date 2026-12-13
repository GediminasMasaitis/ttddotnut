/*
 * ttddotnut - road/town_reach.nut
 * TownReach.widen(station_id, town_id): make a station collect from more of
 * its town by putting single bus or lorry stops on the town's streets and
 * joining them to the station. No vehicle ever needs to call at them: the
 * houses around each piece simply start to hand their passengers and mail to
 * the station. Works for a station of any transport mode and may be called
 * again and again; it only adds what is missing and what the station spread
 * allows. Needs the game to allow distant joining of stations. Like any
 * construction it waits for money when the company is short, so it belongs
 * in a build, not in the periodic upkeep of a company that is broke.
 */

TownReach <- {
	SPACING = 5,           /* tiles kept clear around every station tile and piece */
	MOST = 8,              /* pieces added in one call */
	TRIES = 30,            /* streets tried in one call */
	MIN_HOUSES = 4,        /* houses a piece must reach to be worth a stop */

	/* Returns the number of pieces added. */
	function widen(station_id, town_id) {
		if (!Rules.distant_join || Cargos.passengers == -1) return 0;
		if (!AIStation.IsValidStation(station_id) || !AITown.IsValidTown(town_id)) return 0;
		local kind = pieceKind(station_id);
		if (kind == -1) return 0;
		local before = RoadNet.select();
		local added = spread(station_id, town_id, kind);
		RoadNet.restore(before);
		if (added > 0) Log.info(added + " stop pieces widen " + AIBaseStation.GetName(station_id));
		return added;
	}

	/*
	 * Bus or lorry stops? Road vehicles head for any stop of their kind that
	 * belongs to the station. Vehicles that wait there for a load must stay
	 * on their own stop and off the streets, so a station where buses load
	 * gets lorry stops as pieces and the other way round; any other station
	 * gets bus stops. -1 when both kinds load there.
	 */
	function pieceKind(station_id) {
		local buses = false;
		local lorries = false;
		foreach (line in Lines.usingStation(station_id)) {
			if (line.mode != "road") continue;
			if (line.src_station != station_id && !line.two_way) continue;
			if (RoadStops.kindFor(line.cargo) == AIRoad.ROADVEHTYPE_BUS) buses = true;
			else lorries = true;
		}
		if (buses && lorries) return -1;
		return buses ? AIRoad.ROADVEHTYPE_TRUCK : AIRoad.ROADVEHTYPE_BUS;
	}

	/* Drop the tiles within `gap` of `tile` from a list. */
	function clearAround(spots, tile, gap = 5) {
		local x = Grid.xOf(tile);
		local y = Grid.yOf(tile);
		local low = Grid.at(Util.greater(1, x - gap), Util.greater(1, y - gap));
		local high = Grid.at(Util.lesser(Grid.width - 2, x + gap), Util.lesser(Grid.height - 2, y + gap));
		spots.RemoveRectangle(low, high);
	}

	/* Keep only tiles on which a new part leaves the station within its spread. */
	function confine(spots, station_id) {
		local box = RoadStops.joinBox(station_id);
		if (box == null) {
			spots.Clear();
			return;
		}
		spots.Valuate(AIMap.GetTileX);
		spots.KeepBetweenValue(box[0], box[2]);
		spots.Valuate(AIMap.GetTileY);
		spots.KeepBetweenValue(box[1], box[3]);
	}

	/* Street tiles of the town a piece could go on, valued by the houses each would reach. */
	function candidates(station_id, town_id, kind) {
		local spots = AITileList();
		local box = RoadStops.joinBox(station_id);
		if (box == null) return spots;
		spots.AddRectangle(Grid.at(box[0], box[1]), Grid.at(box[2], box[3]));
		spots.Valuate(AIRoad.IsRoadTile);
		spots.KeepValue(1);
		spots.Valuate(AITile.IsStationTile);
		spots.KeepValue(0);
		spots.Valuate(AITile.GetClosestTown);
		spots.KeepValue(town_id);
		foreach (tile, _ in AITileList_StationType(station_id, AIStation.STATION_ANY)) clearAround(spots, tile, SPACING);
		rate(spots, kind);
		return spots;
	}

	function rate(spots, kind) {
		spots.Valuate(AITile.GetCargoProduction, Cargos.passengers, 1, 1, RoadStops.reach(kind));
		spots.KeepAboveValue(MIN_HOUSES - 1);
	}

	function piece(tile, kind, station_id) {
		if (RoadNet.busy(tile)) return false;
		for (local heading = 1; heading <= 2; heading++) {
			local front = Grid.ahead(tile, heading);
			if (front == -1) continue;
			local done = Act.build(function():(tile, front, kind, station_id) {
				return AIRoad.BuildDriveThroughRoadStation(tile, front, kind, station_id);
			});
			if (done) return true;
			if (Act.refusedByTown()) return false;
		}
		return false;
	}

	function spread(station_id, town_id, kind) {
		local exec = AIExecMode();
		local spots = candidates(station_id, town_id, kind);
		local added = 0;
		local pleaded = false;
		for (local tries = 0; tries < TRIES && added < MOST && spots.Count() > 0; tries++) {
			spots.Sort(AIList.SORT_BY_VALUE, false);
			local tile = spots.Begin();
			if (piece(tile, kind, station_id)) {
				added++;
				clearAround(spots, tile, SPACING);
				confine(spots, station_id);
				rate(spots, kind);
				continue;
			}
			if (Act.refusedByTown()) {
				if (pleaded || !Land.pleaseTown(town_id, AITown.TOWN_RATING_POOR)) break;
				pleaded = true;
				continue;
			}
			spots.RemoveItem(tile);
		}
		return added;
	}
}
