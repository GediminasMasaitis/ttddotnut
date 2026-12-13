/*
 * ttddotnut - water/harbour.nut
 * Docks and ship depots: where a place can have a dock, which docks of two
 * places lie on the same sea, and putting docks and depots on the map.
 *
 * A dock needs a shore tile with a straight slope into the water. Its land
 * tile is `tile`; it faces `heading`, the water half lies one step that way
 * and ships come and go through the tiles beyond. A dock is only of use when
 * a straight run of sea leads from there to an open cell of the sea chart:
 * that cell is its `gate`.
 *
 * A "place" is where a dock is wanted: { kind = "town" | "industry" |
 * "station", id, tile, key }. A station place is the station of another line
 * that the dock has to be joined to.
 *
 * A "site" is a dock that exists or could be built:
 *   tile, heading   as above (heading -1 for the dock an industry brings along)
 *   gate, steps     open cell in front and the tiles from the dock to it
 *   sea             id of the sea the gate is on
 *   score           how well it serves the place
 *   share           percent of the place's cargo the dock can reach
 *   station         station to use as it is, or -1 when the dock is still to build
 *   join            what to pass as the station to join when building
 */

Harbour <- {
	REACH = 10,            /* tiles of sea a dock may have between its front and open sea */
	MAX_SITES = 6,         /* sites kept per place */
	MAX_TESTS = 24,        /* trial builds per place */
	MIN_APART = 12,        /* two docks closer than this are not worth a ship */
	REUSE_RANGE = 30,      /* own docks this near a place are looked at for reuse */
	SAFE_ACCEPTANCE = 16,  /* houses come and go: twice the acceptance the game asks for (8) */
	radius = 5,            /* catchment radius of a dock */
	heading_of = null,     /* slope of a shore tile -> heading of a dock built on it */
	docks = null,          /* station id -> { station, land, heading, gate, steps, sea, depot } */
	shores = null,         /* Memo: place, cargo and role -> sites */
	inland = null,         /* Memo: places with no shore at all within reach (see inlandKey) */
	links = null,          /* Memo: two places and cargo -> link, or false */
	industry_at = null,    /* location tile of an industry -> its id */
	industry_date = 0,
	spare_depot = -1,      /* some depot of ours, for asking about ship capacities */
	refused = false,       /* a town authority turned a trial dock down during the last search */

	function setup() {
		radius = AIStation.GetCoverageRadius(AIStation.STATION_DOCK);
		heading_of = {};
		heading_of[AITile.SLOPE_NE] <- 2;
		heading_of[AITile.SLOPE_SE] <- 3;
		heading_of[AITile.SLOPE_SW] <- 0;
		heading_of[AITile.SLOPE_NW] <- 1;
		docks = {};
		shores = Memo();
		inland = Memo();
		links = Memo();
		industry_at = {};
	}

	/* ---- places ---- */

	function townPlace(id) {
		return { kind = "town", id = id, tile = AITown.GetLocation(id), key = "T" + id };
	}

	function industryPlace(id) {
		return { kind = "industry", id = id, tile = AIIndustry.GetLocation(id), key = "I" + id };
	}

	function stationPlace(id) {
		return { kind = "station", id = id, tile = AIBaseStation.GetLocation(id), key = "S" + id };
	}

	function nodePlace(node) {
		return node.isTown() ? townPlace(node.id) : industryPlace(node.id);
	}

	/* The town or industry whose reference tile this is, or null. */
	function placeAt(tile) {
		local town = AITile.GetClosestTown(tile);
		if (AITown.IsValidTown(town) && AITown.GetLocation(town) == tile) return townPlace(town);
		if (!(tile in industry_at) && AIDate.GetCurrentDate() - industry_date > 30) listIndustries();
		if (!(tile in industry_at)) return null;
		local id = industry_at[tile];
		if (!AIIndustry.IsValidIndustry(id) || AIIndustry.GetLocation(id) != tile) return null;
		return industryPlace(id);
	}

	function listIndustries() {
		industry_at = {};
		industry_date = AIDate.GetCurrentDate();
		local all = AIIndustryList();
		all.Valuate(AIIndustry.GetLocation);
		foreach (id, tile in all) industry_at[tile] <- id;
	}

	/* ---- the docks that exist ---- */

	/* What is known about the dock of a station, read off the map when new; null when it has none. */
	function dockOf(station) {
		if (station in docks) {
			local known = docks[station];
			if (AIStation.GetStationID(known.land) == station) return known;
			delete docks[station];
		}
		local found = readDock(station);
		/* While a sea is being labelled the record may lack its sea: do not keep it. */
		if (found != null && !SeaChart.labelling) docks[station] <- found;
		return found;
	}

	function readDock(station) {
		if (!AIStation.IsValidStation(station) || !AIStation.HasStationType(station, AIStation.STATION_DOCK)) return null;
		local parts = AITileList_StationType(station, AIStation.STATION_DOCK);
		if (parts.IsEmpty()) return null;
		local land = parts.Begin();
		local heading = -1;
		foreach (tile, _ in parts) {
			local slope = AITile.GetSlope(tile);
			if (!(slope in heading_of)) continue;
			land = tile;
			heading = heading_of[slope];
			break;
		}
		local dock = { station = station, land = land, heading = heading, gate = -1, steps = 0, sea = 0, depot = -1 };
		if (heading == -1) {
			/* An industry's own dock stands in the water; any open cell beside it will do. */
			dock.gate = SeaChart.openNear(land, 2);
			dock.steps = SeaChart.CELL;
		} else {
			local way = SeaChart.openAhead(Grid.ahead(land, heading, 2), heading, REACH);
			if (way != null) {
				dock.gate = way[0];
				dock.steps = way[1] + 2;
			}
		}
		if (dock.gate != -1) dock.sea = SeaChart.seaOf(dock.gate);
		return dock;
	}

	function siteOfDock(dock, score, share) {
		return {
			tile = dock.land, heading = dock.heading, gate = dock.gate, steps = dock.steps, sea = dock.sea,
			score = score, share = share, station = dock.station, join = dock.station
		};
	}

	/* ---- finding sites ---- */

	function dockFits(tile, join) {
		if (Act.feasible(function():(tile, join) { return AIMarine.BuildDock(tile, join); })) return true;
		if (Act.refusedByTown()) refused = true;
		return false;
	}

	/* Trial-build the candidates, best first, and keep those that lead to open sea. */
	function prove(rated, join) {
		Util.sortDescending(rated, "score");
		local sites = [];
		local tests = 0;
		foreach (spot in rated) {
			if (sites.len() >= MAX_SITES || tests >= MAX_TESTS) break;
			local way = SeaChart.openAhead(Grid.ahead(spot.tile, spot.heading, 2), spot.heading, REACH);
			if (way == null) continue;
			tests++;
			if (!dockFits(spot.tile, join)) continue;
			local sea = SeaChart.seaOf(way[0]);
			if (sea == 0) continue;
			sites.append({
				tile = spot.tile, heading = spot.heading, gate = way[0], steps = way[1] + 2, sea = sea,
				score = spot.score, share = spot.share, station = -1, join = join
			});
		}
		return sites;
	}

	/*
	 * How well a dock on `tile` would serve a town: null when it would not do
	 * the job, else { score, share }. `whole` is the town's acceptance of the
	 * cargo taken over all of it; houses accept roughly as they produce, so
	 * the part of it in the dock's catchment tells what part of the town's
	 * cargo the dock will see.
	 */
	function townCover(tile, place, cargo, loads, takes, whole) {
		local accepted = AITile.GetCargoAcceptance(tile, cargo, 1, 1, radius);
		if (takes && accepted < SAFE_ACCEPTANCE) return null;
		if (loads && AITile.GetCargoProduction(tile, cargo, 1, 1, radius) < 1) return null;
		local share = Util.lesser(100, accepted * 100 / whole);
		local score = Util.lesser(accepted, 100) - 2 * AIMap.DistanceManhattan(tile, place.tile);
		return { score = score, share = loads ? share : 100 };
	}

	function townSites(place, cargo, loads, takes) {
		local reach = radius + Util.clamp(AITown.GetPopulation(place.id) / 250, 4, 14);
		local whole = Util.greater(1, AITile.GetCargoAcceptance(place.tile, cargo, 1, 1, reach));
		local shore = Grid.aroundList(place.tile, reach);
		shore.Valuate(AITile.IsCoastTile);
		shore.KeepValue(1);
		if (shore.IsEmpty()) return noShore(place, loads);
		local rated = [];
		foreach (tile, _ in shore) {
			local slope = AITile.GetSlope(tile);
			if (!(slope in heading_of) || !Land.free(tile)) continue;
			local cover = townCover(tile, place, cargo, loads, takes, whole);
			if (cover == null) continue;
			rated.append({ tile = tile, heading = heading_of[slope], score = cover.score, share = cover.share });
		}
		local sites = prove(rated, AIStation.STATION_NEW);
		foreach (dock in docksNear(place)) {
			if (AIStation.GetNearestTown(dock.station) != place.id) continue;
			if (loads && Lines.loadingAtStation(dock.station, cargo).len() > 0) continue;
			local cover = townCover(dock.land, place, cargo, loads, takes, whole);
			if (cover != null) sites.append(siteOfDock(dock, cover.score + 60, cover.share));
		}
		return sites;
	}

	function industrySites(place, cargo, loads, takes) {
		local id = place.id;
		if (AIIndustry.HasDock(id)) {
			local dock = dockOf(AIStation.GetStationID(AIIndustry.GetDockLocation(id)));
			return (dock == null || dock.sea == 0) ? [] : [siteOfDock(dock, 0, 100)];
		}
		local near = loads ? AITileList_IndustryProducing(id, radius) : AITileList_IndustryAccepting(id, radius);
		local sites = [];
		foreach (dock in docksNear(place)) {
			if (!near.HasItem(dock.land)) continue;
			if (takes && AITile.GetCargoAcceptance(dock.land, cargo, 1, 1, radius) < 8) continue;
			if (loads && Lines.loadingAtStation(dock.station, cargo).len() > 0) continue;
			sites.append(siteOfDock(dock, 160 - AIMap.DistanceManhattan(dock.land, place.tile), 100));
		}
		near.Valuate(AITile.IsCoastTile);
		near.KeepValue(1);
		if (near.IsEmpty() && sites.len() == 0) return noShore(place, loads);
		local rated = [];
		foreach (tile, _ in near) {
			local slope = AITile.GetSlope(tile);
			if (!(slope in heading_of) || !Land.free(tile)) continue;
			if (takes && AITile.GetCargoAcceptance(tile, cargo, 1, 1, radius) < 8) continue;
			rated.append({ tile = tile, heading = heading_of[slope], score = 100 - AIMap.DistanceManhattan(tile, place.tile), share = 100 });
		}
		sites.extend(prove(rated, AIStation.STATION_NEW));
		return sites;
	}

	/*
	 * Under what name a place without a shore is remembered. Around an
	 * industry the tiles that count differ for loading and for unloading.
	 */
	function inlandKey(place, loads) {
		if (place.kind != "industry") return place.key;
		return place.key + (loads ? ":out" : ":in");
	}

	/* A place far from any shore need not be searched again for a long time. */
	function noShore(place, loads) {
		inland.remember(inlandKey(place, loads), 1000);
		return [];
	}

	/* Shore within reach of a station where a dock could be joined to it. */
	function joinSites(place) {
		if (!Rules.distant_join) return [];
		local shore = Grid.aroundList(place.tile, Rules.station_spread - 2);
		shore.Valuate(AITile.IsCoastTile);
		shore.KeepValue(1);
		local rated = [];
		foreach (tile, _ in shore) {
			local slope = AITile.GetSlope(tile);
			if (!(slope in heading_of) || !Land.free(tile)) continue;
			rated.append({ tile = tile, heading = heading_of[slope], score = -AIMap.DistanceManhattan(tile, place.tile), share = 100 });
		}
		return prove(rated, place.id);
	}

	/* The station of another line: the dock it has, or else where one can be joined to it. */
	function stationSites(place) {
		local dock = dockOf(place.id);
		if (dock == null) return joinSites(place);
		return dock.sea == 0 ? [] : [siteOfDock(dock, 0, 100)];
	}

	/* Our docks close to a place that lead to open sea. */
	function docksNear(place) {
		local out = [];
		local stations = AIStationList(AIStation.STATION_DOCK);
		stations.Valuate(AIStation.GetDistanceManhattanToTile, place.tile);
		stations.KeepBelowValue(REUSE_RANGE);
		foreach (station, _ in stations) {
			local dock = dockOf(station);
			if (dock != null && dock.sea != 0 && dock.heading != -1) out.append(dock);
		}
		return out;
	}

	/*
	 * The docks a place could use for a cargo, existing or new; `loads` and
	 * `takes` say what the ships do there. Remembered for a year or so.
	 */
	function sitesFor(place, cargo, loads, takes) {
		local slot = place.key + ":" + cargo + ":" + (loads ? 1 : 0) + (takes ? 1 : 0);
		local known = shores.recall(slot);
		if (known != null) return known;
		if (inland.has(inlandKey(place, loads))) return [];
		refused = false;
		local sites;
		if (place.kind == "town") sites = townSites(place, cargo, loads, takes);
		else if (place.kind == "industry") sites = industrySites(place, cargo, loads, takes);
		else sites = stationSites(place);
		/* An authority that said no may think again before long. */
		shores.remember(slot, (sites.len() == 0 && refused) ? 60 : 400, sites);
		return sites;
	}

	/* ---- pairing two places ---- */

	/*
	 * The best pair of docks for a service from place `a` to place `b`:
	 * { src, dst (sites), distance (tiles between the docks), sail (tiles to
	 * sail one way), share }, or null when the places are not on one sea or
	 * the way round the land is too long.
	 */
	function link(a, b, cargo, two_way) {
		local slot = a.key + ">" + b.key + ":" + cargo + ":" + (two_way ? 2 : 1);
		local known = links.recall(slot);
		if (known != null) return known == false ? null : known;
		local found = findLink(a, b, cargo, two_way);
		links.remember(slot, 300, found == null ? false : found);
		return found;
	}

	function findLink(a, b, cargo, two_way) {
		local from = sitesFor(a, cargo, true, two_way);
		if (from.len() == 0) return null;
		local to = sitesFor(b, cargo, two_way, true);
		local pairs = [];
		foreach (src in from) {
			foreach (dst in to) {
				if (src.sea != dst.sea || (src.station != -1 && src.station == dst.station)) continue;
				local apart = AIMap.DistanceManhattan(src.tile, dst.tile);
				if (apart < MIN_APART) continue;
				pairs.append({
					src = src, dst = dst, distance = apart,
					score = src.score + dst.score - SeaChart.directLength(src.gate, dst.gate) / 2
				});
			}
		}
		Util.sortDescending(pairs, "score");
		for (local i = 0; i < pairs.len() && i < 3; i++) {
			local pair = pairs[i];
			/* A ship that has to sail twice the distance it is paid for is not worth having. */
			local sail = SeaChart.sailLength(pair.src.gate, pair.dst.gate, 2 * Util.greater(pair.distance, 30));
			if (sail < 0) continue;
			return {
				src = pair.src, dst = pair.dst, distance = pair.distance,
				sail = sail + pair.src.steps + pair.dst.steps,
				share = two_way ? Util.lesser(pair.src.share, pair.dst.share) : pair.src.share
			};
		}
		return null;
	}

	/* Something changed at a place: search it again next time. */
	function forgetPlace(key) {
		local head = key + ":";
		local as_source = key + ">";
		local as_target = ">" + key + ":";
		foreach (memo in [shores, links]) {
			local dead = [];
			foreach (slot, _ in memo.entries) {
				if (slot.find(head) == 0 || slot.find(as_source) == 0 || slot.find(as_target) != null) dead.append(slot);
			}
			foreach (slot in dead) memo.forget(slot);
		}
	}

	/* ---- building ---- */

	/* What two docks and two depots cost. */
	function outlay() {
		return 2 * AIMarine.GetBuildCost(AIMarine.BT_DOCK) + 2 * AIMarine.GetBuildCost(AIMarine.BT_DEPOT) + Bank.priced(2000);
	}

	/* Put the dock of a site on the map, or take the one that is there. Returns the station, or -1. */
	function raise(site, journal) {
		if (site.station != -1) return dockOf(site.station) != null ? site.station : -1;
		local tile = site.tile;
		local join = site.join;
		local command = function():(tile, join) { return AIMarine.BuildDock(tile, join); };
		local built = Act.build(command);
		if (!built && Act.refusedByTown() && Land.pleaseTown(AITile.GetClosestTown(tile), AITown.TOWN_RATING_POOR)) {
			built = Act.build(command);
		}
		if (!built) return -1;
		journal.tile(tile);
		local station = AIStation.GetStationID(tile);
		docks[station] <- {
			station = station, land = tile, heading = site.heading,
			gate = site.gate, steps = site.steps, sea = site.sea, depot = -1
		};
		return station;
	}

	function isOwnDepot(tile) {
		return tile != -1 && AIMarine.IsWaterDepotTile(tile) && AICompany.IsMine(AITile.GetOwner(tile));
	}

	/* Some depot of ours, or -1. */
	function anyDepot() {
		if (isOwnDepot(spare_depot)) return spare_depot;
		local depots = AIDepotList(AITile.TRANSPORT_WATER);
		spare_depot = depots.IsEmpty() ? -1 : depots.Begin();
		return spare_depot;
	}

	/* A line remembers its depots across a save; tell the dock about it again. */
	function noteDepot(station, depot) {
		local dock = dockOf(station);
		if (dock != null && dock.depot == -1 && isOwnDepot(depot)) dock.depot = depot;
	}

	/* Every tile of the rectangle between two corners is plain sea. */
	function allSea(corner_a, corner_b, count) {
		local tiles = AITileList();
		tiles.AddRectangle(corner_a, corner_b);
		if (tiles.Count() != count) return false;
		tiles.Valuate(AITile.IsSeaTile);
		tiles.KeepValue(1);
		return tiles.Count() == count;
	}

	/*
	 * Two tiles for a depot near a dock, as [north tile, south tile]. Beside
	 * the lane ships take out of the dock, with sea all around so that nothing
	 * gets blocked; failing that, in the middle of the gate cell.
	 */
	function depotSpot(dock) {
		if (dock.heading != -1) {
			local x = Grid.xOf(dock.land);
			local y = Grid.yOf(dock.land);
			local ax = Grid.step_x[dock.heading];
			local ay = Grid.step_y[dock.heading];
			local sx = Grid.step_x[Grid.turnRight(dock.heading)];
			local sy = Grid.step_y[Grid.turnRight(dock.heading)];
			local furthest = Util.lesser(7, dock.steps + 1);
			for (local off = 2; off <= 4; off++) {
				for (local along = 3; along <= furthest; along++) {
					foreach (side in [1, -1]) {
						local far_x = x + (along + 2) * ax + side * (off + 1) * sx;
						local far_y = y + (along + 2) * ay + side * (off + 1) * sy;
						if (!Grid.inside(far_x, far_y)) continue;
						local near = Grid.at(x + (along - 1) * ax, y + (along - 1) * ay);
						if (!allSea(near, Grid.at(far_x, far_y), 4 * (off + 2))) continue;
						local first = Grid.at(x + along * ax + side * off * sx, y + along * ay + side * off * sy);
						local second = first + Grid.step[dock.heading];
						return first < second ? [first, second] : [second, first];
					}
				}
			}
		}
		if (dock.gate == -1) return null;
		local corner = SeaChart.cornerOf(dock.gate);
		if (!allSea(corner, corner + 3 + 2 * Grid.width, 12)) return null;
		return [corner + 1 + Grid.width, corner + 2 + Grid.width];
	}

	/* An own depot close to the dock and on the same sea, or -1. */
	function depotNear(dock) {
		local depots = AIDepotList(AITile.TRANSPORT_WATER);
		depots.Valuate(AIMap.DistanceManhattan, dock.land);
		depots.KeepBelowValue(REACH + 6);
		depots.Sort(AIList.SORT_BY_VALUE, true);
		foreach (tile, _ in depots) {
			local cell = SeaChart.openNear(tile, 1);
			if (cell != -1 && SeaChart.seaOf(cell) == dock.sea) return tile;
		}
		return -1;
	}

	/* The depot serving the dock of a station: the one it has, or a new one. -1 when none fits. */
	function depotFor(station, journal) {
		local dock = dockOf(station);
		if (dock == null) return -1;
		if (isOwnDepot(dock.depot)) return dock.depot;
		dock.depot = depotNear(dock);
		if (dock.depot != -1) return dock.depot;
		local spot = depotSpot(dock);
		if (spot == null) return -1;
		if (!Act.build(function():(spot) { return AIMarine.BuildWaterDepot(spot[0], spot[1]); })) return -1;
		journal.tile(spot[0]);
		dock.depot = spot[0];
		ShipModel.depotBuilt();
		return dock.depot;
	}

	/* ---- taking things away ---- */

	/* Remove the dock of a station (other parts of the station stay). */
	function removeDock(station) {
		local dock = dockOf(station);
		if (dock == null || dock.heading == -1) return;
		local land = dock.land;
		Act.patient(function():(land) { return AIMarine.RemoveDock(land); });
		if (station in docks) delete docks[station];
	}

	function removeDepot(tile) {
		if (!isOwnDepot(tile)) return;
		Act.patient(function():(tile) { return AIMarine.RemoveWaterDepot(tile); });
		foreach (dock in docks) {
			if (dock.depot == tile) dock.depot = -1;
		}
	}
}
