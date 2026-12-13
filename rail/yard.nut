/*
 * ttddotnut - rail/yard.nut
 * Yard: a rail station with the tracks in front of its platforms.
 * Yards: finding a place for one.
 *
 * Every yard is a dead-end terminus. Its tiles are addressed in a frame of
 * its own: `ahead` counts from the buffer stops towards the open end of the
 * platforms and beyond, `across` counts the platforms from left to right as
 * seen when looking out of the yard.
 *
 *   1 platform     2 platforms          3 platforms
 *                                          A  D          A = arrival port, D = departure port
 *       AD            A  D                 |  |          | = straight lead
 *      (|)            |  |                 X  X          X = crossover between the two running lines
 *      (J)            X  X                 |  Y  /       Y = junction for the third platform
 *       P             P  P                 P  P  P       J = junction for the depot, when there is one
 *
 * Trains keep right, so they arrive on the left column and leave on the
 * right one. The crossover row holds both diagonals, which lets every
 * platform be reached from the arrival line and reach the departure line.
 * An optional depot sits left of the crossover (or junction) row and is
 * linked to every platform and to the departure line. The leads make sure
 * that a train coming off a diagonal runs straight for a tile before the
 * line may bend: the game can forbid trains to turn by 90 degrees. There
 * are no signals inside a yard: the path signals of the line reserve a route
 * through it.
 */

class Yard {
	origin = -1;           /* platform tile at the buffer stop of the leftmost platform */
	heading = 0;           /* direction in which trains leave */
	platforms = 1;
	length = 4;            /* platform length, tiles */
	with_depot = false;
	join = -1;             /* station this yard is to become a part of, or -1 */
	station = -1;          /* station id once built */
	depot = -1;            /* depot tile once built */
	out = 0;               /* tile index step along `ahead` */
	side = 0;              /* tile index step along `across` */
	score = 0;             /* how well the site did in the search */

	constructor(origin_tile, out_heading, platform_count, platform_length, depot_wanted) {
		origin = origin_tile;
		heading = out_heading;
		platforms = platform_count;
		length = platform_length;
		with_depot = depot_wanted;
		out = Grid.step[out_heading];
		side = Grid.step[Grid.turnRight(out_heading)];
	}

	function at(across, ahead) {
		return origin + across * side + ahead * out;
	}

	/* Rows of track between the platforms and the ports. */
	static function rowsFor(platform_count, depot_wanted) {
		if (platform_count == 1) return depot_wanted ? 2 : 0;
		return platform_count;
	}

	/* The row just outside the yard, where the line begins. */
	function portRow() {
		return length + Yard.rowsFor(platforms, with_depot);
	}

	/* The rectangle covering all platforms over some rows: [top corner, size x, size y]. */
	function span(first_row, row_count) {
		local a = at(0, first_row);
		local b = at(platforms - 1, first_row + row_count - 1);
		local ax = a % Grid.width;
		local ay = a / Grid.width;
		local bx = b % Grid.width;
		local by = b / Grid.width;
		local x = ax < bx ? ax : bx;
		local y = ay < by ? ay : by;
		return [y * Grid.width + x, abs(ax - bx) + 1, abs(ay - by) + 1];
	}

	/* The row with the crossover, or with the depot junction of a single platform. */
	function junctionRow() {
		return portRow() - 2;
	}

	function depotSite() {
		return at(-1, junctionRow());
	}

	/* Where the line connects: { arrives = [port], departs = [port] }, a port being { tile, from }. */
	function ports() {
		local row = portRow();
		local left = { tile = at(0, row), from = at(0, row - 1) };
		if (platforms == 1) return { arrives = [left], departs = [left] };
		return { arrives = [left], departs = [{ tile = at(1, row), from = at(1, row - 1) }] };
	}

	/* Every rail piece of the throat as [neighbour, tile, neighbour]. */
	function pieces() {
		local list = [];
		local row = length;
		if (platforms == 1) {
			if (!with_depot) return list;
			local site = depotSite();
			list.append([at(0, row - 1), at(0, row), at(0, row + 1)]);
			list.append([site, at(0, row), at(0, row - 1)]);
			list.append([site, at(0, row), at(0, row + 1)]);
			list.append([at(0, row), at(0, row + 1), at(0, row + 2)]);
			return list;
		}
		if (platforms == 3) {
			list.append([at(0, row - 1), at(0, row), at(0, row + 1)]);
			list.append([at(1, row - 1), at(1, row), at(1, row + 1)]);
			list.append([at(2, row), at(1, row), at(1, row + 1)]);
			list.append([at(2, row - 1), at(2, row), at(1, row)]);
			row++;
		}
		for (local across = 0; across < 2; across++) {
			local tile = at(across, row);
			local partner = at(1 - across, row);
			list.append([at(across, row - 1), tile, at(across, row + 1)]);
			list.append([at(across, row - 1), tile, partner]);
			list.append([at(across, row + 1), tile, partner]);
			list.append([tile, at(across, row + 1), at(across, row + 2)]);
		}
		if (with_depot) {
			local site = depotSite();
			list.append([site, at(0, row), at(1, row)]);
			list.append([site, at(0, row), at(0, row - 1)]);
		}
		return list;
	}

	/*
	 * The pieces of the throat joined into runs one command lays: a piece and
	 * the next one straight on from it on the tile behind go down together.
	 * Each run is [neighbour, first tile, tile after the last].
	 */
	function pieceRuns() {
		local runs = [];
		local list = pieces();
		local used = array(list.len(), false);
		foreach (index, piece in list) {
			if (used[index]) continue;
			used[index] = true;
			local run = [piece[0], piece[1], piece[2]];
			local stride = piece[2] - piece[1];
			if (piece[1] - piece[0] == stride) {
				local grown = true;
				while (grown) {
					grown = false;
					foreach (later, other in list) {
						if (used[later] || other[0] != run[2] - stride || other[1] != run[2] || other[2] != run[2] + stride) continue;
						used[later] = true;
						run[2] = other[2];
						grown = true;
					}
				}
			}
			runs.append(run);
		}
		return runs;
	}

	/* Tiles the yard stands on (not the ports). */
	function ownTiles() {
		local list = [];
		local rows = portRow();
		for (local across = 0; across < platforms; across++) {
			for (local ahead = 0; ahead < rows; ahead++) list.append(at(across, ahead));
		}
		if (with_depot) list.append(depotSite());
		return list;
	}

	/* Tiles to keep other construction off while the line is not there yet: the yard and its approach. */
	function claim() {
		local list = ownTiles();
		local row = portRow();
		for (local across = -1; across <= platforms; across++) {
			for (local ahead = row; ahead < row + 4; ahead++) list.append(at(across, ahead));
		}
		return list;
	}

	/* ---- building ---- */

	function refusedBy() {
		return AITile.GetClosestTown(at(0, length / 2));
	}

	function placeStation() {
		local area = span(0, length);
		local corner = area[0];
		local track = Grid.alongX(heading) ? AIRail.RAILTRACK_NE_SW : AIRail.RAILTRACK_NW_SE;
		local count = platforms;
		local size = length;
		local target = AIStation.STATION_NEW;
		if (join != -1) target = Rules.distant_join ? join : AIStation.STATION_JOIN_ADJACENT;
		local command = function():(corner, track, count, size, target) {
			return AIRail.BuildRailStation(corner, track, count, size, target);
		};
		if (Act.build(command)) return true;
		if (!Act.refusedByTown()) return false;
		/* The town does not like us enough: plant trees and ask once more. */
		if (!Land.pleaseTown(refusedBy(), AITown.TOWN_RATING_POOR)) {
			Act.last_error = AIError.ERR_LOCAL_AUTHORITY_REFUSES;
			return false;
		}
		return Act.build(command);
	}

	/*
	 * Put the yard on the map. The journal gets everything that can be undone
	 * tile by tile; a yard joined to another station is only ever taken away
	 * with remove(), because bulldozing one of its tiles would take the other
	 * station's platforms along.
	 */
	function build(journal) {
		local area = span(0, portRow() + 1);
		if (!Land.level(area[0], area[1], area[2])) return false;
		local level = AITile.GetMaxHeight(at(0, 0));
		if (with_depot && !Land.level(depotSite(), 1, 1, level)) return false;
		if (!Bank.await(Bank.priced(platforms > 1 ? 15000 : 6000), 200)) return false;

		if (!placeStation()) return false;
		station = AIStation.GetStationID(at(0, 0));
		if (join != -1 && station != join) {
			remove();
			return false;
		}
		if (join == -1) journal.tile(at(0, 0));

		/* Noted piece by piece before anything is laid, so a run that stops half-way is still taken up whole. */
		foreach (piece in pieces()) journal.rail(piece[0], piece[1], piece[2]);
		foreach (run in pieceRuns()) {
			if (!Act.build(function():(run) { return AIRail.BuildRail(run[0], run[1], run[2]); })) return false;
		}
		if (with_depot) {
			local site = depotSite();
			local front = at(0, junctionRow());
			if (!Act.build(function():(site, front) { return AIRail.BuildRailDepot(site, front); })) return false;
			journal.tile(site);
			depot = site;
		}
		return true;
	}

	/* Take the yard off the map. True when its station tiles are gone. */
	function remove() {
		local exec = AIExecMode();
		if (with_depot && AIRail.IsRailDepotTile(depotSite()) && AICompany.IsMine(AITile.GetOwner(depotSite()))) {
			local site = depotSite();
			Act.patient(function():(site) { return AITile.DemolishTile(site); });
		}
		depot = -1;
		foreach (piece in pieces()) {
			if (!AIRail.IsRailTile(piece[1]) || !AICompany.IsMine(AITile.GetOwner(piece[1]))) continue;
			Act.patient(function():(piece) { return AIRail.RemoveRail(piece[0], piece[1], piece[2]); });
		}
		local area = span(0, length);
		local first = area[0];
		local last = first + (area[1] - 1) + (area[2] - 1) * Grid.width;
		local gone = true;
		if ((AIRail.IsRailStationTile(first) || AIRail.IsRailStationTile(last)) && AICompany.IsMine(AITile.GetOwner(first))) {
			gone = Act.patient(function():(first, last) { return AIRail.RemoveRailStationTileRectangle(first, last, false); });
		}
		Yards.dropPieces(station);
		return gone;
	}

	function pack() {
		return {
			origin = origin, heading = heading, platforms = platforms, length = length,
			with_depot = with_depot, join = join, station = station, depot = depot
		};
	}

	static function unpack(data) {
		local yard = Yard(data.origin, data.heading, data.platforms, data.length, data.with_depot);
		yard.join = data.join;
		yard.station = data.station;
		yard.depot = data.depot;
		return yard;
	}
}

Yards <- {
	FINALISTS = 5,         /* workable sites compared before one is taken */
	PROBES = 40,           /* candidates looked at closely per search */
	WIDE_PROBES = 100,     /* the same where a stop piece may serve the place: far more ground to choose from */
	reach = 4,             /* catchment radius of a rail station */
	spoiled = null,        /* Memo: sites no track could be built from */

	function setup() {
		reach = AIStation.GetCoverageRadius(AIStation.STATION_TRAIN);
		spoiled = Memo();
	}

	function siteKey(origin, heading) {
		return origin + ":" + heading;
	}

	/* The site let us down (no track could be laid from it, or it could not be built on): leave it alone for a while. */
	function spoil(yard, days) {
		spoiled.remember(siteKey(yard.origin, yard.heading), days);
	}

	/* The four headings with how well each points from `here` towards `there` (+10 .. -10), best first. */
	function headingsTowards(here, there) {
		local dx = there % Grid.width - here % Grid.width;
		local dy = there / Grid.width - here / Grid.width;
		local far = sqrt((dx * dx + dy * dy).tofloat());
		if (far < 1) far = 1.0;
		local rows = [];
		for (local heading = 0; heading < 4; heading++) {
			local along = (Grid.step_x[heading] * dx + Grid.step_y[heading] * dy) * 10 / far;
			rows.append({ heading = heading, points = along.tointeger() });
		}
		Util.sortDescending(rows, "points");
		return rows;
	}

	/* Bounding box [x0, y0, x1, y1] of the tiles in a list. */
	function boxOf(tiles) {
		local copy = AIList();
		copy.AddList(tiles);
		copy.Valuate(AIMap.GetTileX);
		copy.Sort(AIList.SORT_BY_VALUE, true);
		local x0 = copy.GetValue(copy.Begin());
		copy.Sort(AIList.SORT_BY_VALUE, false);
		local x1 = copy.GetValue(copy.Begin());
		copy.Valuate(AIMap.GetTileY);
		copy.Sort(AIList.SORT_BY_VALUE, true);
		local y0 = copy.GetValue(copy.Begin());
		copy.Sort(AIList.SORT_BY_VALUE, false);
		local y1 = copy.GetValue(copy.Begin());
		return [x0, y0, x1, y1];
	}

	function townSpan(town) {
		local people = AITown.GetPopulation(town);
		return reach + Util.clamp(2 + (sqrt(people.tofloat()) / 7).tointeger(), 4, 12);
	}

	/*
	 * Where the top corner of the platform rectangle may lie so that the
	 * station can serve what it is for: [x0, y0, x1, y1], or null.
	 */
	function regionFor(want, plat_x, plat_y) {
		if (want.join != -1) {
			local parts = AITileList_StationType(want.join, AIStation.STATION_ANY);
			if (parts.IsEmpty()) return null;
			local box = boxOf(parts);
			local spread = Rules.station_spread;
			return [box[2] - spread + 1, box[3] - spread + 1, box[0] + spread - plat_x, box[1] + spread - plat_y];
		}
		local place = want.node;
		if (place.isTown()) {
			local center = place.tile();
			local half = townSpan(place.id);
			local x = center % Grid.width;
			local y = center / Grid.width;
			return [x - half - plat_x + 1, y - half - plat_y + 1, x + half, y + half];
		}
		if (!("served" in want)) {
			want.served <- want.loads ? AITileList_IndustryProducing(place.id, reach) : AITileList_IndustryAccepting(place.id, reach);
		}
		if (want.served.IsEmpty()) return null;
		local box = boxOf(want.served);
		if (want.wide) {
			/* Within station spread of a tile beside the industry will do: a stop piece can go there. */
			local spread = Rules.station_spread;
			return [box[0] + 2 - spread, box[1] + 2 - spread, box[2] - 1 + spread - plat_x, box[3] - 1 + spread - plat_y];
		}
		return [box[0] - plat_x + 1, box[1] - plat_y + 1, box[2], box[3]];
	}

	/*
	 * Collect the placements of one heading that are free and serve the
	 * cargo, and put each with a first score into the list `found`. Returns
	 * what is needed to turn a list entry into a yard, or null when there are none.
	 */
	function collect(want, heading, points, found) {
		local count = want.platforms;
		local depth = want.length + Yard.rowsFor(count, want.depot) + 1;   /* platforms, throat and the port row */
		local along_x = Grid.alongX(heading);
		local size_x = along_x ? depth : count;
		local size_y = along_x ? count : depth;
		local plat_x = along_x ? want.length : count;
		local plat_y = along_x ? count : want.length;
		local out_x = Grid.step_x[heading];
		local out_y = Grid.step_y[heading];
		local right = Grid.turnRight(heading);
		/* From the top corner of the whole footprint to that of the platforms, and to the yard's origin. */
		local plat_dx = out_x < 0 ? depth - want.length : 0;
		local plat_dy = out_y < 0 ? depth - want.length : 0;
		local origin_dx = (out_x < 0 ? depth - 1 : 0) + (Grid.step_x[right] < 0 ? count - 1 : 0);
		local origin_dy = (out_y < 0 ? depth - 1 : 0) + (Grid.step_y[right] < 0 ? count - 1 : 0);

		local region = regionFor(want, plat_x, plat_y);
		if (region == null) return null;
		local x0 = Util.clamp(region[0] - plat_dx, 4, Grid.width - 5 - size_x);
		local y0 = Util.clamp(region[1] - plat_dy, 4, Grid.height - 5 - size_y);
		local x1 = Util.clamp(region[2] - plat_dx, 4, Grid.width - 5 - size_x);
		local y1 = Util.clamp(region[3] - plat_dy, 4, Grid.height - 5 - size_y);
		if (x1 < x0 || y1 < y0) return null;
		local corners = AITileList();
		corners.AddRectangle(Grid.at(x0, y0), Grid.at(x1, y1));
		corners.Valuate(AITile.IsBuildableRectangle, size_x, size_y);
		corners.KeepValue(1);
		if (corners.IsEmpty()) return null;

		/* The cargo tests look at the platform rectangle, which has its own top corner. */
		local plat_shift = plat_dy * Grid.width + plat_dx;
		local plats = AIList();
		foreach (corner, _ in corners) plats.AddItem(corner + plat_shift, 0);
		local every = null;
		if (want.wide) {
			every = AIList();
			every.AddList(plats);
		}
		if (want.unloads) {
			plats.Valuate(AITile.GetCargoAcceptance, want.cargo, plat_x, plat_y, reach);
			plats.KeepAboveValue(7);
		}
		if (want.loads) {
			plats.Valuate(AITile.GetCargoProduction, want.cargo, plat_x, plat_y, reach);
			plats.KeepAboveValue(0);
		}
		if (every != null) keepPieceServed(want, plats, every, plat_x, plat_y);
		if (plats.IsEmpty()) return null;

		local frame = {
			heading = heading, points = points, plat_x = plat_x, plat_y = plat_y,
			origin_shift = (origin_dy - plat_dy) * Grid.width + origin_dx - plat_dx
		};
		if (want.join == -1 && want.node.isTown()) rateInTown(want, plats, frame, found);
		else rateByNearness(want, plats, frame, found);
		return frame;
	}

	/* The yard a rated placement stands for. Placements are keyed by platform corner and heading. */
	function yardOf(want, key, frames) {
		local frame = frames[key & 3];
		local yard = Yard((key >> 2) + frame.origin_shift, frame.heading, want.platforms, want.length, want.depot);
		yard.join = want.join;
		return yard;
	}

	/* Distance of every platform rectangle's middle to a tile, as a list keyed like `plats`. */
	function distances(plats, frame, tile) {
		local list = AIList();
		list.AddList(plats);
		list.Valuate(AIMap.DistanceManhattan, shifted(tile, -frame.plat_x / 2, -frame.plat_y / 2));
		return list;
	}

	/* At an industry, or when joining a station: facing the other end and as close as can be. */
	function rateByNearness(want, plats, frame, found) {
		local anchor = want.join != -1 ? AIBaseStation.GetLocation(want.join) : want.node.tile();
		local near = distances(plats, frame, anchor);
		foreach (plat, _ in plats) found.AddItem(plat * 4 + frame.heading, frame.points - near.GetValue(plat));
	}

	/*
	 * In a town: many houses in reach, on the side that faces the other end,
	 * and not far from the centre, so that stops joined to the station later
	 * can still lie in the middle of the town. Houses in reach count for more
	 * when nothing will widen the catchment.
	 */
	function rateInTown(want, plats, frame, found) {
		local center = want.node.tile();
		local near = distances(plats, frame, center);
		local facing = distances(plats, frame, want.toward);
		local base = AIMap.DistanceManhattan(center, want.toward);
		local weight = want.loads ? (Rail.has("TownReach") ? 1 : 4) : 0;
		foreach (plat, gain in plats) {
			local outside = Util.greater(0, near.GetValue(plat) - 5);
			local score = frame.points + gain * weight / 4 - 3 * outside + (base - facing.GetValue(plat)) / 2;
			found.AddItem(plat * 4 + frame.heading, score);
		}
	}

	/* The tile moved by an offset, kept on the map. */
	function shifted(tile, dx, dy) {
		local x = Util.clamp(tile % Grid.width + dx, 1, Grid.width - 2);
		local y = Util.clamp(tile / Grid.width + dy, 1, Grid.height - 2);
		return Grid.at(x, y);
	}

	/*
	 * How many corners of the rectangle must move to make it flat; -1 when it
	 * cannot be done. Must run in test mode: every move is tried, because a
	 * corner shared with a house or a road next door cannot be moved.
	 */
	function earthworks(corner, size_x, size_y) {
		local target = Land.levelTarget(corner, size_x, size_y);
		if (target < 0) return -1;
		local moves = 0;
		for (local dy = 0; dy <= size_y; dy++) {
			local row = corner + dy * Grid.width;
			for (local dx = 0; dx <= size_x; dx++) {
				local vertex = row + dx;
				local height = AITile.GetCornerHeight(vertex, AITile.CORNER_N);
				if (height == target) continue;
				if (Land.vertexWet(vertex)) return -1;
				local done = height < target ? AITile.RaiseTile(vertex, AITile.SLOPE_N) : AITile.LowerTile(vertex, AITile.SLOPE_N);
				if (!done && AIError.GetLastError() != AIError.ERR_NOT_ENOUGH_CASH) return -1;
				moves++;
			}
		}
		return moves;
	}

	/*
	 * Room for the line to start, as points: free tiles straight ahead of each
	 * port, flat ones counting double, and for a double line the free tiles of
	 * the aprons either side, where its two tracks swing apart or come round to
	 * meet. -1 when the ports are boxed in. A single track gets away with two
	 * free tiles; two tracks need five, and most of their aprons.
	 */
	function approach(yard) {
		local row = yard.portRow();
		local twin = yard.platforms > 1;
		local least = twin ? 5 : 2;
		local points = 0;
		for (local across = 0; across < (twin ? 2 : 1); across++) {
			for (local ahead = row + 1; ahead <= row + 6; ahead++) {
				local tile = yard.at(across, ahead);
				if (!Grid.insideTile(tile) || !Land.free(tile) || AITile.HasTransportType(tile, AITile.TRANSPORT_ROAD)) {
					if (ahead <= row + least) return -1;
					break;
				}
				points += Land.isFlat(tile) ? 2 : 1;
			}
		}
		if (!twin) return points;
		local open = 0;
		for (local across = -2; across <= 3; across++) {
			for (local ahead = row; ahead <= row + 4; ahead++) {
				local tile = yard.at(across, ahead);
				if (Grid.insideTile(tile) && Land.free(tile)) open++;
			}
		}
		if (open < 22) return -1;
		return points + open / 2;
	}

	/*
	 * Is the ground in front of the ports open country, or a pocket shut in by
	 * rails, roads, houses and water? Walks over free tiles from the port
	 * fronts and answers true once it has seen `enough` of them. A line can
	 * leave a pocket only by bridge, and mostly not at all.
	 */
	function openFront(yard, enough) {
		/* The yard's own tiles count as seen from the start: one lookup a neighbour instead of two. */
		local seen = {};
		foreach (tile in yard.ownTiles()) seen[tile] <- true;
		local row = yard.portRow();
		local edge = [];
		for (local across = 0; across < (yard.platforms > 1 ? 2 : 1); across++) {
			local tile = yard.at(across, row);
			seen[tile] <- true;
			edge.append(tile);
		}
		local count = 0;
		local step = Grid.step;
		local held = Land.held;
		local tile_api = AITile;
		local road = AITile.TRANSPORT_ROAD;
		while (edge.len() > 0) {
			local next_edge = [];
			foreach (tile in edge) {
				foreach (offset in step) {
					local near = tile + offset;
					if (near in seen) continue;
					seen[near] <- true;
					/* Land.free(), in place */
					if (!tile_api.IsBuildable(near) || (near in held) || tile_api.HasTransportType(near, road)) continue;
					/* Enough is enough: the rest of the ring changes nothing. */
					if (++count >= enough) return true;
					next_edge.append(near);
				}
			}
			edge = next_edge;
		}
		return count >= enough;
	}

	/* The rail pieces on a tile that reach its edge towards each heading. */
	function edgePieces(heading) {
		switch (heading) {
			case 0: return AIRail.RAILTRACK_NE_SW | AIRail.RAILTRACK_NW_NE | AIRail.RAILTRACK_NE_SE;
			case 1: return AIRail.RAILTRACK_NW_SE | AIRail.RAILTRACK_SW_SE | AIRail.RAILTRACK_NE_SE;
			case 2: return AIRail.RAILTRACK_NE_SW | AIRail.RAILTRACK_SW_SE | AIRail.RAILTRACK_NW_SW;
		}
		return AIRail.RAILTRACK_NW_SE | AIRail.RAILTRACK_NW_NE | AIRail.RAILTRACK_NW_SW;
	}

	/*
	 * A rail piece, a platform or a depot mouth that touches the tile behind
	 * our buffer stops from the far side would grow together with the platform
	 * track and let trains stray onto the other line.
	 */
	function abutsRail(yard) {
		local along_x = Grid.alongX(yard.heading);
		local reaching = edgePieces(yard.heading);
		for (local across = 0; across < yard.platforms; across++) {
			local behind = yard.at(across, -1);
			if (AIRail.IsRailStationTile(behind)) {
				local lies_x = AIRail.GetRailStationDirection(behind) == AIRail.RAILTRACK_NE_SW;
				if (lies_x == along_x) return true;
			} else if (AIRail.IsRailDepotTile(behind)) {
				if (AIRail.GetRailDepotFrontTile(behind) == yard.at(across, 0)) return true;
			} else if (AIRail.IsRailTile(behind)) {
				if ((AIRail.GetRailTracks(behind) & reaching) != 0) return true;
			}
		}
		return false;
	}

	/* Would another industry taking the same cargo sit as close to the station as the one we mean? */
	function rivalSink(yard, want, direct) {
		if (want.join != -1 || !want.unloads || want.node.isTown()) return false;
		local middle = yard.at(0, yard.length / 2);
		local sinks = AIIndustryList_CargoAccepting(want.cargo);
		sinks.Valuate(AIIndustry.GetDistanceManhattanToTile, middle);
		if (!direct) {
			/* Served through a stop piece beside it: nothing else that takes the cargo may be near the platforms. */
			sinks.KeepBelowValue(reach + yard.length + 2);
			sinks.RemoveItem(want.node.id);
			return sinks.Count() > 0;
		}
		sinks.KeepBelowValue(AIIndustry.GetDistanceManhattanToTile(want.node.id, middle) + reach + 2);
		return sinks.Count() > 1;
	}

	function coversIndustry(yard, want) {
		if (!("served" in want)) return true;
		local area = yard.span(0, yard.length);
		local covered = AITileList();
		covered.AddRectangle(area[0], area[0] + area[1] - 1 + (area[2] - 1) * Grid.width);
		covered.KeepList(want.served);
		return !covered.IsEmpty();
	}

	/*
	 * Felling trees near a town costs standing with its council, and a council
	 * that thinks poorly of us allows no stop on its streets afterwards. Would
	 * clearing the ground for this yard leave it without the stop piece it is
	 * to serve the town through?
	 */
	function turnsCouncil(yard, want) {
		if (!want.wide || !want.node.isTown()) return false;
		local town = AITile.GetTownAuthority(yard.at(0, yard.length / 2));
		if (!AITown.IsValidTown(town)) return false;
		local area = yard.span(0, yard.portRow());
		local trees = AITileList();
		trees.AddRectangle(area[0], area[0] + area[1] - 1 + (area[2] - 1) * Grid.width);
		trees.Valuate(AITile.HasTreeOnTile);
		trees.KeepValue(1);
		return standing(town) - 35 * trees.Count() < -190;
	}

	/* The least our rating with a town can be, on the game's scale of -1000 .. 1000. */
	function standing(town) {
		switch (AITown.GetRating(town, Bank.me)) {
			case AITown.TOWN_RATING_NONE: return 500;
			case AITown.TOWN_RATING_APPALLING: return -1000;
			case AITown.TOWN_RATING_VERY_POOR: return -399;
			case AITown.TOWN_RATING_POOR: return -199;
			case AITown.TOWN_RATING_MEDIOCRE: return 1;
			case AITown.TOWN_RATING_GOOD: return 201;
			case AITown.TOWN_RATING_VERY_GOOD: return 401;
			case AITown.TOWN_RATING_EXCELLENT: return 601;
		}
		return 801;
	}

	/* What rules a candidate out at a glance, or null. */
	function quickFault(yard) {
		if (spoiled.has(siteKey(yard.origin, yard.heading))) return "spoiled";
		if (abutsRail(yard)) return "rails behind";
		local area = yard.span(0, yard.portRow() + 1);
		if (!Land.freeRect(area[0], area[1], area[2])) return "taken";
		if (yard.with_depot && !Land.free(yard.depotSite())) return "no depot room";
		return null;
	}

	/*
	 * The close look at one candidate. Returns what is wrong with it, or null
	 * when it will do; `yard.score` is then corrected for what was seen.
	 */
	function inspect(yard, want) {
		local area = yard.span(0, yard.portRow() + 1);
		local moves = earthworks(area[0], area[1], area[2]);
		if (moves < 0) return "rough ground";
		local room = approach(yard);
		if (room < 0) return "boxed in";
		local direct = coversIndustry(yard, want);
		if (!direct && (!want.wide || spotsInReach(yard, want).len() == 0)) return "out of reach";
		if (rivalSink(yard, want, direct)) return "rival taker";
		if (!openFront(yard, 80)) return "in a pocket";
		if (turnsCouncil(yard, want)) return "council would turn";

		local plat = yard.span(0, yard.length);
		local track = Grid.alongX(yard.heading) ? AIRail.RAILTRACK_NE_SW : AIRail.RAILTRACK_NW_SE;
		local target = want.join == -1 ? AIStation.STATION_NEW : (Rules.distant_join ? want.join : AIStation.STATION_JOIN_ADJACENT);
		if (!AIRail.BuildRailStation(plat[0], track, yard.platforms, yard.length, target)) {
			local problem = AIError.GetLastError();
			/* On ground that still has to be levelled only the errors that levelling cannot cure count. */
			local fatal = problem == AIError.ERR_AREA_NOT_CLEAR || problem == AIError.ERR_OWNED_BY_ANOTHER_COMPANY
				|| problem == AIStation.ERR_STATION_TOO_CLOSE_TO_ANOTHER_STATION || problem == AIStation.ERR_STATION_TOO_MANY_STATIONS
				|| problem == AIStation.ERR_STATION_TOO_MANY_STATIONS_IN_TOWN;
			if (problem == AIError.ERR_LOCAL_AUTHORITY_REFUSES) yard.score -= 8;
			else if (fatal || moves == 0) return AIError.GetLastErrorString();
		}
		yard.score += room / 2 - 3 * moves;
		return null;
	}

	/*
	 * Find a site. `want` holds:
	 *   node       the town or industry to serve (unused when joining)
	 *   join       station the yard must become part of, or -1
	 *   cargo      main cargo
	 *   loads      cargo is picked up here
	 *   unloads    cargo is delivered here
	 *   toward     tile of the other end of the line
	 *   platforms  1, 2 or 3
	 *   length     platform length in tiles
	 *   depot      build a depot beside the throat
	 * (the search adds `served`, the tiles from which an industry can be served,
	 * `wide` and `spots`, see below).
	 * Returns a Yard that is not built yet, or null.
	 *
	 * Sites whose platforms serve the place themselves come first. Only when
	 * there is none does a second pass look at the ground further out, from
	 * where a stop piece joined to the station can serve it (`want.wide`).
	 */
	function find(want) {
		local test = AITestMode();
		local trial_costs = AIAccounting();    /* keeps what the trials "cost" out of the caller's books */
		want.wide <- false;
		local best = findAmong(want, PROBES);
		if (best != null || want.join != -1 || !piecesPossible()) return best;
		want.wide = true;
		best = findAmong(want, WIDE_PROBES);
		want.wide = false;
		return best;
	}

	/* One pass of the search over the placements `want.wide` allows. Runs in test mode. */
	function findAmong(want, probes) {
		local here = want.join != -1 ? AIBaseStation.GetLocation(want.join) : want.node.tile();
		local found = AIList();
		local frames = {};
		foreach (row in headingsTowards(here, want.toward)) {
			/* A yard facing away from the other end is the last resort. */
			if (row.points < -5 && !found.IsEmpty()) break;
			local frame = collect(want, row.heading, row.points, found);
			if (frame != null) frames[row.heading] <- frame;
		}
		found.Sort(AIList.SORT_BY_VALUE, false);
		local best = null;
		local fit = 0;
		local looked = 0;
		local faults = {};
		foreach (key, score in found) {
			if (looked >= probes || fit >= FINALISTS) break;
			local yard = yardOf(want, key, frames);
			yard.score = score;
			local fault = quickFault(yard);
			if (fault == null) {
				looked++;
				fault = inspect(yard, want);
			}
			if (fault != null) {
				faults[fault] <- (fault in faults) ? faults[fault] + 1 : 1;
				continue;
			}
			fit++;
			if (best == null || yard.score > best.score) best = yard;
		}
		if (best == null) {
			local text = "no yard site for " + (want.join != -1 ? "a join" : want.node.name()) + ": "
				+ want.platforms + "x" + want.length + ", " + found.Count() + " placements";
			foreach (fault, count in faults) text += ", " + count + " " + fault;
			Log.debug(text);
		}
		return best;
	}

	/* Try the wanted platform length first, then shorter ones down to `least`. */
	function findShrinking(want, least) {
		local wanted = want.length;
		for (local length = wanted; length >= least; length--) {
			want.length = length;
			local yard = find(want);
			if (yard != null) return yard;
			Duty.pulse();
		}
		want.length = wanted;
		return null;
	}

	/*
	 * Build a yard for `want`, starting with the site `first` when one was
	 * picked already. A site that turns out not to work is given up and the
	 * next best one tried. Returns the built yard or null.
	 */
	function establish(want, least, first, journal) {
		local yard = first;
		for (local attempt = 0; attempt < 3; attempt++) {
			if (yard == null) yard = findShrinking(want, least);
			if (yard == null) return null;
			local notes = Journal();
			if (yard.build(notes) && serve(yard, want, notes)) {
				journal.absorb(notes);
				return yard;
			}
			Log.debug("yard at " + Grid.text(yard.origin) + " failed: " + Act.errorText());
			local refused = Act.refusedByTown();
			yard.remove();
			notes.undo();
			spoil(yard, 400);
			if (refused) {
				Act.last_error = AIError.ERR_LOCAL_AUTHORITY_REFUSES;
				return null;
			}
			yard = null;
		}
		return null;
	}

	/* ---- service through stop pieces joined to the yard's station ---- */

	/*
	 * A yard need not reach its town or industry with its own platforms. With
	 * the road mode loaded and distant joining allowed, a single road stop -
	 * on a street of the town, or on a free tile beside the industry - can be
	 * joined to the yard's station, and the station then accepts and collects
	 * there. No vehicle ever calls at such a piece. This lets a yard stand
	 * anywhere within station spread of a good spot for the piece.
	 */
	function piecesPossible() {
		return Rules.distant_join && Rail.has("TownReach") && Rail.has("RoadStops") && Rail.has("RoadNet");
	}

	/* Is the street on this tile a straight piece along `heading`, with no road off to either side? */
	function straightStreet(tile, heading) {
		local left = Grid.ahead(tile, Grid.turnLeft(heading));
		local right = Grid.ahead(tile, Grid.turnRight(heading));
		if (left == -1 || right == -1) return false;
		if (AIRoad.AreRoadTilesConnected(tile, left) || AIRoad.AreRoadTilesConnected(tile, right)) return false;
		local back = Grid.ahead(tile, Grid.reverse(heading));
		return AIRoad.AreRoadTilesConnected(tile, Grid.ahead(tile, heading)) || (back != -1 && AIRoad.AreRoadTilesConnected(tile, back));
	}

	/* Can a drive-through stop go on this tile? Runs in test mode with the road type selected. */
	function stopFits(tile) {
		local street = AIRoad.IsRoadTile(tile);
		for (local heading = 1; heading <= 2; heading++) {
			local front = Grid.ahead(tile, heading);
			if (front == -1) continue;
			/* A council that refuses hides every other objection, so bends and junctions are ruled out here. */
			if (street && !straightStreet(tile, heading)) continue;
			if (RoadStops.stopTestOk(tile, front, AIRoad.ROADVEHTYPE_BUS, AIStation.STATION_NEW)) return true;
		}
		return false;
	}

	/* Tiles around a place from which a stop would serve the cargo as the yard must, best first. */
	function spotsAround(want) {
		local radius = RoadStops.reach(AIRoad.ROADVEHTYPE_BUS);
		local place = want.node;
		if (!place.isTown()) {
			local plots = RoadStops.industryTiles(place.id, want.cargo, want.loads, want.unloads, radius);
			plots.Valuate(AITile.IsBuildable);
			plots.KeepValue(1);
			plots.Valuate(AITile.GetSlope);
			plots.KeepValue(AITile.SLOPE_FLAT);
			plots.Valuate(AIMap.DistanceManhattan, want.toward);
			plots.Sort(AIList.SORT_BY_VALUE, true);
			return plots;
		}
		local streets = Grid.aroundList(place.tile(), townSpan(place.id));
		streets.Valuate(AIRoad.IsRoadTile);
		streets.KeepValue(1);
		streets.Valuate(AITile.IsStationTile);
		streets.KeepValue(0);
		streets.Valuate(AITile.GetClosestTown);
		streets.KeepValue(place.id);
		RoadStops.keepServing(streets, want.cargo, want.loads, want.unloads, radius);
		streets.Sort(AIList.SORT_BY_VALUE, false);
		return streets;
	}

	/*
	 * The spots where a stop piece can really be put, as an array of a few
	 * tiles; kept in `want.spots`. Runs in test mode.
	 */
	function pieceSpots(want) {
		if ("spots" in want) return want.spots;
		local spots = [];
		local tried = 0;
		local before = RoadNet.select();
		foreach (tile, _ in spotsAround(want)) {
			if (++tried > 80 || spots.len() >= 20) break;
			if (RoadNet.busy(tile) || (!AIRoad.IsRoadTile(tile) && !Land.free(tile))) continue;
			if (stopFits(tile)) spots.append(tile);
		}
		RoadNet.restore(before);
		want.spots <- spots;
		return spots;
	}

	/* The same for a caller that builds: a site found in the first pass never needed the spots. */
	function learnSpots(want) {
		if ("spots" in want) return;
		local test = AITestMode();
		pieceSpots(want);
	}

	/* The platform corners from which one of the spots lies within the station spread. */
	function spotReach(want, plat_x, plat_y) {
		local spread = Rules.station_spread;
		local corners = AITileList();
		foreach (spot in pieceSpots(want)) {
			corners.AddRectangle(shifted(spot, 1 - spread, 1 - spread), shifted(spot, spread - plat_x, spread - plat_y));
		}
		return corners;
	}

	/*
	 * The second pass: of `every` free placement keep those that reach the
	 * place only through a stop piece, in `plats` (which held the ones whose
	 * platforms serve it; those were looked at in the first pass).
	 */
	function keepPieceServed(want, plats, every, plat_x, plat_y) {
		every.RemoveList(plats);
		every.KeepList(spotReach(want, plat_x, plat_y));
		plats.Clear();
		plats.AddList(every);
		/* The rating of placements in a town counts what their own platforms would collect. */
		if (want.loads) plats.Valuate(AITile.GetCargoProduction, want.cargo, plat_x, plat_y, reach);
		else plats.Valuate(AITile.GetCargoAcceptance, want.cargo, plat_x, plat_y, reach);
	}

	/* The spots that lie within station spread of a yard's platforms and clear of the yard itself. */
	function spotsInReach(yard, want) {
		local list = [];
		if (!("spots" in want)) return list;
		local area = yard.span(0, yard.length);
		local x0 = Grid.xOf(area[0]);
		local y0 = Grid.yOf(area[0]);
		local spread = Rules.station_spread;
		local own = {};
		foreach (tile in yard.claim()) own[tile] <- true;
		foreach (spot in want.spots) {
			local x = Grid.xOf(spot);
			local y = Grid.yOf(spot);
			if (x < x0 + area[1] - spread || x > x0 + spread - 1 || y < y0 + area[2] - spread || y > y0 + spread - 1) continue;
			if (!(spot in own)) list.append(spot);
		}
		return list;
	}

	/* Does the station as it stands take the cargo? Right as soon as a part has been added. */
	function accepts(station, cargo) {
		return AICargoList_StationAccepting(station).HasItem(cargo);
	}

	/* One stop piece joined to a station; a town that refuses is pleaded with once. */
	function joinPiece(spot, kind, station) {
		if (TownReach.piece(spot, kind, station)) return true;
		if (!Act.refusedByTown()) return false;
		if (!Land.pleaseTown(AITile.GetClosestTown(spot), AITown.TOWN_RATING_POOR)) {
			Act.last_error = AIError.ERR_LOCAL_AUTHORITY_REFUSES;
			return false;
		}
		return TownReach.piece(spot, kind, station);
	}

	/*
	 * Join stop pieces to the yard's station: until it accepts the cargo
	 * (`for_acceptance`), else just one. Returns the number built.
	 */
	function addPieces(yard, want, journal, for_acceptance) {
		local kind = TownReach.pieceKind(yard.station);
		if (kind == -1) return 0;
		learnSpots(want);
		local before = RoadNet.select();
		local built = 0;
		foreach (spot in spotsInReach(yard, want)) {
			if (!joinPiece(spot, kind, yard.station)) continue;
			/* Noted twice: taking a stop off a tile of our own leaves a stub of road to be cleared. */
			journal.tile(spot);
			journal.tile(spot);
			built++;
			if (!for_acceptance || accepts(yard.station, want.cargo) || built >= 3) break;
		}
		RoadNet.restore(before);
		if (built > 0) Log.debug(built + " stop pieces join the yard at " + Grid.text(yard.origin) + " to " + want.node.name());
		return built;
	}

	/*
	 * Make sure the built yard's station serves its place, adding stop pieces
	 * where its own platforms do not. False when the station ends up without
	 * what the line needs.
	 */
	function serve(yard, want, journal) {
		if (want.join != -1) return true;
		local pieces = piecesPossible();
		if (want.unloads && !accepts(yard.station, want.cargo)) {
			if (pieces) addPieces(yard, want, journal, true);
			if (!accepts(yard.station, want.cargo)) {
				Log.debug("the yard at " + Grid.text(yard.origin) + " does not get " + Cargos.label(want.cargo) + " accepted: " + Act.errorText());
				return false;
			}
		}
		if (!want.loads || !pieces) return true;
		if (!want.node.isTown()) return coversIndustry(yard, want) || addPieces(yard, want, journal, false) > 0;
		local area = yard.span(0, yard.length);
		if (AITile.GetCargoProduction(area[0], want.cargo, area[1], area[2], reach) > 0) return true;
		return TownReach.widen(yard.station, want.node.id) > 0;
	}

	/*
	 * When the last platforms of a station are gone and no line of another
	 * kind calls there, the stop pieces joined to it have no purpose left.
	 */
	function dropPieces(station) {
		if (!AIStation.IsValidStation(station) || !piecesPossible()) return;
		if (!AITileList_StationType(station, AIStation.STATION_TRAIN).IsEmpty()) return;
		foreach (line in Lines.usingStation(station)) {
			if (line.mode != "rail") return;
		}
		local stops = AITileList_StationType(station, AIStation.STATION_BUS_STOP | AIStation.STATION_TRUCK_STOP);
		foreach (tile, _ in stops) {
			if (!AIRoad.IsDriveThroughRoadStationTile(tile)) continue;
			Act.patient(function():(tile) { return AIRoad.RemoveRoadStation(tile); });
			RoadNet.release([tile]);
			/* A piece beside an industry stood on a bit of road of its own. */
			if (AIRoad.IsRoadTile(tile) && AICompany.IsMine(AITile.GetOwner(tile)) && !RoadNet.busy(tile)) AITile.DemolishTile(tile);
		}
	}

	function pack() {
		return spoiled.pack();
	}

	function unpack(data) {
		spoiled.unpack(data);
	}
}
