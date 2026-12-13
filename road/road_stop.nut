/*
 * ttddotnut - road/road_stop.nut
 * Where road vehicles load and unload.
 *
 * The standard stop is a "ring": one drive-through stop with a little loop
 * of private road around it, six tiles in all, so vehicles drive in, load
 * and come out again without reversing and queue off the public road:
 *
 *      R - R        S = the stop, R = road
 *      S   R
 *      R - R
 *
 * Where a town leaves no room for that, a single stop is put on one of its
 * streets instead. Both kinds can be built as a new station or joined to a
 * station that exists (the unloading point of a feeder).
 *
 * A "site" is a stop that has been found but not built:
 *   { stop, front, tiles, ring, kind, join, origin, size_x, size_y }
 * A built stop is remembered as a plain table (it goes into the savegame):
 *   { station, stop, tiles, ring, own }      own = the station is ours alone
 */

RoadStops <- {
	TRIES = 60,            /* tiles looked at per search */

	function kindFor(cargo) {
		return AIRoad.GetRoadVehicleTypeForCargo(cargo);
	}

	function reach(kind) {
		local facility = kind == AIRoad.ROADVEHTYPE_BUS ? AIStation.STATION_BUS_STOP : AIStation.STATION_TRUCK_STOP;
		return AIStation.GetCoverageRadius(facility);
	}

	/* ---- the ring ---- */

	/*
	 * The six tiles of a ring whose stop lies along `heading` with the return
	 * road on the `side` heading: [stop, front, back, beside front, beside
	 * stop, beside back]. Null when it leaves the map.
	 */
	function ringTiles(stop, heading, side) {
		local front = Grid.ahead(stop, heading);
		local back = Grid.ahead(stop, Grid.reverse(heading));
		local beside = Grid.ahead(stop, side);
		if (front == -1 || back == -1 || beside == -1) return null;
		local shift = beside - stop;
		return [stop, front, back, front + shift, beside, back + shift];
	}

	function lowest(tiles) {
		local x = Grid.width;
		local y = Grid.height;
		foreach (tile in tiles) {
			if (Grid.xOf(tile) < x) x = Grid.xOf(tile);
			if (Grid.yOf(tile) < y) y = Grid.yOf(tile);
		}
		return Grid.at(x, y);
	}

	function allFlat(tiles) {
		foreach (tile in tiles) {
			if (AITile.GetSlope(tile) != AITile.SLOPE_FLAT) return false;
		}
		return true;
	}

	function allFree(tiles) {
		foreach (tile in tiles) {
			if (!Land.free(tile) || RoadNet.busy(tile)) return false;
		}
		return true;
	}

	/* Would the game let the stop be built? A town's refusal is left for the builder to argue with. */
	function stopTestOk(stop, front, kind, join) {
		if (AIRoad.BuildDriveThroughRoadStation(stop, front, kind, join)) return true;
		return AIError.GetLastError() == AIError.ERR_LOCAL_AUTHORITY_REFUSES;
	}

	/*
	 * A ring with its stop on `stop`, or null. `box` (optional) is
	 * [x0, y0, x1, y1] the whole ring must stay inside. With `flat_only`
	 * no site that needs earthworks is taken.
	 */
	function ringAt(stop, kind, join, flat_only, box) {
		for (local variant = 0; variant < 4; variant++) {
			local heading = 1 + (variant & 1);
			local side = (variant & 2) ? Grid.turnLeft(heading) : Grid.turnRight(heading);
			local tiles = ringTiles(stop, heading, side);
			if (tiles == null || !allFree(tiles)) continue;
			if (box != null && !insideBox(tiles, box)) continue;
			local origin = lowest(tiles);
			local size_x = Grid.alongX(heading) ? 3 : 2;
			local size_y = 5 - size_x;
			if (allFlat(tiles)) {
				if (!stopTestOk(stop, tiles[1], kind, join)) continue;
			} else if (flat_only || !Land.level(origin, size_x, size_y, -1, true)) {
				continue;
			}
			return {
				stop = stop, front = tiles[1], tiles = tiles, ring = true, kind = kind, join = join,
				origin = origin, size_x = size_x, size_y = size_y
			};
		}
		return null;
	}

	function insideBox(tiles, box) {
		foreach (tile in tiles) {
			local x = Grid.xOf(tile);
			local y = Grid.yOf(tile);
			if (x < box[0] || y < box[1] || x > box[2] || y > box[3]) return false;
		}
		return true;
	}

	/* The first ring that fits on the ranked tiles: level ground first, earthworks second. */
	function firstRing(spots, kind, join, box) {
		foreach (flat_only in [true, false]) {
			local tried = 0;
			foreach (spot, _ in spots) {
				if (++tried > TRIES) break;
				local site = ringAt(spot, kind, join, flat_only, box);
				if (site != null) return site;
			}
			Duty.pulse();
		}
		return null;
	}

	/* ---- a stop on a street ---- */

	function streetAt(tile, kind, join) {
		if (!AIRoad.IsRoadTile(tile) || AITile.IsStationTile(tile) || RoadNet.busy(tile)) return null;
		for (local heading = 1; heading <= 2; heading++) {
			local front = Grid.ahead(tile, heading);
			if (front == -1 || !stopTestOk(tile, front, kind, join)) continue;
			return { stop = tile, front = front, tiles = [tile], ring = false, kind = kind, join = join };
		}
		return null;
	}

	function firstStreet(spots, kind, join) {
		local tried = 0;
		foreach (spot, _ in spots) {
			if (++tried > TRIES) break;
			local site = streetAt(spot, kind, join);
			if (site != null) return site;
		}
		return null;
	}

	/* ---- where to look ---- */

	/* Keep the tiles from which a stop would serve the cargo as wanted. */
	function keepServing(list, cargo, loads, unloads, radius) {
		if (unloads) {
			list.Valuate(AITile.GetCargoAcceptance, cargo, 1, 1, radius);
			list.KeepAboveValue(7);
		}
		if (loads) {
			list.Valuate(AITile.GetCargoProduction, cargo, 1, 1, radius);
			list.KeepAboveValue(0);
		}
	}

	function industryTiles(id, cargo, loads, unloads, radius) {
		local list = loads ? AITileList_IndustryProducing(id, radius) : AITileList_IndustryAccepting(id, radius);
		keepServing(list, cargo, loads, unloads, radius);
		return list;
	}

	function townRadius(town) {
		return 3 + (sqrt(AITown.GetPopulation(town).tofloat()) / 12).tointeger();
	}

	/* Order tiles: near the centre first, and of those the side facing `toward`. */
	function rankTown(list, center, toward) {
		list.Valuate(function(tile, center, toward) {
			return 3 * AIMap.DistanceManhattan(tile, center) + AIMap.DistanceManhattan(tile, toward);
		}, center, toward);
		list.Sort(AIList.SORT_BY_VALUE, true);
	}

	/* The tiles of a list that pass a yes/no test of the game, as a new list. */
	function subset(list, test) {
		local out = AITileList();
		out.AddList(list);
		out.Valuate(test);
		out.KeepValue(1);
		return out;
	}

	/*
	 * A stop at a town or industry for a line whose other end is at `toward`.
	 * `loads` / `unloads` say what the vehicles do there. Null when no place is found.
	 */
	function findAt(place, cargo, loads, unloads, toward) {
		/*
		 * The test mode must outlive the searches below. Squirrel drops a
		 * function's locals before a call made in its return statement, so
		 * every result is put in a local first.
		 */
		local test = AITestMode();
		local kind = kindFor(cargo);
		local radius = reach(kind);
		local site = place.isIndustry()
			? atIndustry(place.id, cargo, loads, unloads, kind, radius, toward)
			: atTown(place, cargo, loads, unloads, kind, radius, toward);
		return site;
	}

	function atIndustry(id, cargo, loads, unloads, kind, radius, toward) {
		local spots = subset(industryTiles(id, cargo, loads, unloads, radius), AITile.IsBuildable);
		spots.Valuate(AIMap.DistanceManhattan, toward);
		spots.Sort(AIList.SORT_BY_VALUE, true);
		return firstRing(spots, kind, AIStation.STATION_NEW, null);
	}

	function atTown(place, cargo, loads, unloads, kind, radius, toward) {
		local center = place.tile();
		local served = Grid.aroundList(center, townRadius(place.id) + radius);
		keepServing(served, cargo, loads, unloads, radius);
		local plots = subset(served, AITile.IsBuildable);
		rankTown(plots, center, toward);
		local site = firstRing(plots, kind, AIStation.STATION_NEW, null);
		if (site != null) return site;
		local streets = subset(served, AIRoad.IsRoadTile);
		rankTown(streets, center, toward);
		return firstStreet(streets, kind, AIStation.STATION_NEW);
	}

	/* [x0, y0, x1, y1] of all tiles of a station. */
	function stationBox(station) {
		local tiles = AITileList_StationType(station, AIStation.STATION_ANY);
		if (tiles.Count() == 0) return null;
		tiles.Valuate(AIMap.GetTileX);
		tiles.Sort(AIList.SORT_BY_VALUE, true);
		local x0 = tiles.GetValue(tiles.Begin());
		tiles.Sort(AIList.SORT_BY_VALUE, false);
		local x1 = tiles.GetValue(tiles.Begin());
		tiles.Valuate(AIMap.GetTileY);
		tiles.Sort(AIList.SORT_BY_VALUE, true);
		local y0 = tiles.GetValue(tiles.Begin());
		tiles.Sort(AIList.SORT_BY_VALUE, false);
		local y1 = tiles.GetValue(tiles.Begin());
		return [x0, y0, x1, y1];
	}

	/* The area in which a new part keeps the station within the allowed spread. */
	function joinBox(station) {
		local box = stationBox(station);
		if (box == null) return null;
		local spread = Rules.station_spread;
		return [
			Util.greater(1, box[2] - spread + 1), Util.greater(1, box[3] - spread + 1),
			Util.lesser(Grid.width - 2, box[0] + spread - 1), Util.lesser(Grid.height - 2, box[1] + spread - 1)
		];
	}

	/*
	 * A stop that will be part of an existing station, for vehicles arriving
	 * from `toward`: a ring beside the station, or a stop on a street near
	 * it (looked for first when `street_first`). Null when there is no room.
	 */
	function findJoined(station, cargo, toward, street_first = false) {
		if (!Rules.distant_join) return null;
		local test = AITestMode();
		local box = joinBox(station);
		if (box == null) return null;
		local kind = kindFor(cargo);
		local home = AIBaseStation.GetLocation(station);
		local area = AITileList();
		area.AddRectangle(Grid.at(box[0], box[1]), Grid.at(box[2], box[3]));
		local plots = subset(area, AITile.IsBuildable);
		rankJoined(plots, home, toward);
		local streets = subset(area, AIRoad.IsRoadTile);
		rankJoined(streets, home, toward);
		local site = street_first ? firstStreet(streets, kind, station) : firstRing(plots, kind, station, box);
		if (site == null) site = street_first ? firstRing(plots, kind, station, box) : firstStreet(streets, kind, station);
		return site;
	}

	/* Order tiles: close to the station first, and of those the side facing `toward`. */
	function rankJoined(list, home, toward) {
		list.Valuate(function(tile, home, toward) {
			return 4 * AIMap.DistanceManhattan(tile, home) + AIMap.DistanceManhattan(tile, toward);
		}, home, toward);
		list.Sort(AIList.SORT_BY_VALUE, true);
	}

	/* The drive-through stop of a kind that a station has nearest to `from`, or -1. */
	function nearestStop(station, kind, from) {
		local facility = kind == AIRoad.ROADVEHTYPE_BUS ? AIStation.STATION_BUS_STOP : AIStation.STATION_TRUCK_STOP;
		local stops = AITileList_StationType(station, facility);
		stops.Valuate(AIRoad.IsDriveThroughRoadStationTile);
		stops.KeepValue(1);
		if (stops.Count() == 0) return -1;
		stops.Valuate(AIMap.DistanceManhattan, from);
		stops.Sort(AIList.SORT_BY_VALUE, true);
		return stops.Begin();
	}

	/* ---- building ---- */

	function raiseStop(site) {
		local command = function():(site) {
			return AIRoad.BuildDriveThroughRoadStation(site.stop, site.front, site.kind, site.join);
		};
		if (Act.build(command)) return true;
		if (!Act.refusedByTown()) return false;
		local town = AITile.GetClosestTown(site.stop);
		if (!Land.pleaseTown(town, AITown.TOWN_RATING_POOR)) {
			Act.last_error = AIError.ERR_LOCAL_AUTHORITY_REFUSES;
			return false;
		}
		return Act.build(command);
	}

	function flatten(site) {
		return Land.level(site.origin, site.size_x, site.size_y) && allFlat(site.tiles);
	}

	function ringRoads(site) {
		local t = site.tiles;
		return RoadWorks.road(t[2], t[0]) && RoadWorks.road(t[0], t[1])
			&& RoadWorks.road(t[1], t[3]) && RoadWorks.road(t[3], t[5]) && RoadWorks.road(t[5], t[2]);
	}

	/*
	 * Build a site. What goes onto the map is noted in `journal`; on failure
	 * the caller aborts it. Returns the record of the built stop or null.
	 */
	function build(site, journal) {
		local exec = AIExecMode();
		local record = raise(site, journal);
		if (record == null) {
			Log.debug((site.ring ? "ring" : "street") + " stop at " + Grid.text(site.stop) + " not built: " + Act.errorText());
		}
		return record;
	}

	function raise(site, journal) {
		if (site.ring) {
			if (!allFlat(site.tiles) && !flatten(site)) return null;
			/* Noted before the stop, so that on undo the loop road goes after the stop has. */
			foreach (tile in site.tiles) journal.tile(tile);
		}
		if (!raiseStop(site)) return null;
		journal.tile(site.stop);
		if (site.ring && !ringRoads(site)) return null;
		RoadNet.claim(site.tiles);
		return {
			station = AIStation.GetStationID(site.stop), stop = site.stop, tiles = site.tiles,
			ring = site.ring, own = site.join == AIStation.STATION_NEW
		};
	}

	/* ---- removal ---- */

	function removeStopTile(tile) {
		if (!AIRoad.IsDriveThroughRoadStationTile(tile) || !RoadNet.mine(tile)) return;
		Act.patient(function():(tile) { return AIRoad.RemoveRoadStation(tile); });
	}

	/*
	 * Give up a built stop. A station of our own goes completely, with every
	 * stop tile that was joined to it later; of a shared station only this
	 * stop is taken away.
	 */
	function remove(record) {
		local exec = AIExecMode();
		if (record.own && AIStation.IsValidStation(record.station)) {
			local parts = AITileList_StationType(record.station, AIStation.STATION_BUS_STOP | AIStation.STATION_TRUCK_STOP);
			foreach (tile, _ in parts) removeStopTile(tile);
		} else {
			removeStopTile(record.stop);
		}
		local idle = RoadNet.release(record.tiles);
		if (!record.ring || !Rules.infra_upkeep) return;
		foreach (tile in idle) {
			if (RoadNet.mine(tile) && AIRoad.IsRoadTile(tile)) {
				Act.patient(function():(tile) { return AITile.DemolishTile(tile); });
			}
		}
	}
}
