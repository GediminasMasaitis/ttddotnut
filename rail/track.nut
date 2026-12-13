/*
 * ttddotnut - rail/track.nut
 * RailTrack: one built, continuous railway track between two yards.
 *
 * The track is remembered as the list of its tiles in travel order. The rail
 * piece on a tile follows from its neighbours in the list; two consecutive
 * tiles that are not adjacent are the two ends of a bridge or tunnel.
 */

class RailTrack {
	tiles = null;          /* from the start port to the end port */
	one_way = false;       /* signalled for travel from the first tile to the last */
	head = -1;             /* the yard tile the track leaves from (before tiles[0]) */
	tail = -1;             /* the yard tile the track runs into (after the last tile) */
	depots = null;         /* side depots, each [depot tile, track tile, tile before, tile after] */
	climbs = null;         /* train length -> steepest climb, worked out when asked */
	patience = 0;          /* waits left for trains in the way during one remove() or convertTo() */
	span_at = null;        /* index -> a bridge or tunnel leads from this tile to the next */
	plain_at = null;       /* index -> the tile carries a rail piece of this track */
	straight_at = null;    /* index -> the track runs straight across the tile */

	constructor(tile_list, head_tile, tail_tile, is_one_way) {
		tiles = tile_list;
		head = head_tile;
		tail = tail_tile;
		one_way = is_one_way;
		depots = [];
		climbs = {};
		shape();
	}

	/*
	 * Work out once what the shape questions below are asked over and over:
	 * building, signalling and guiding a second track along this one ask them
	 * of every tile, several times each. The tile list never changes after
	 * this, except that remove() empties it.
	 */
	function shape() {
		local list = tiles;
		local count = list.len();
		span_at = array(count, false);
		plain_at = array(count, true);
		straight_at = array(count, false);
		local prev = head;
		local was_span = false;
		local last = count - 1;
		for (local index = 0; index < count; index++) {
			local tile = list[index];
			local next = index < last ? list[index + 1] : tail;
			local span = index < last && AIMap.DistanceManhattan(tile, next) > 1;
			span_at[index] = span;
			plain_at[index] = !span && !was_span;
			straight_at[index] = tile - prev == next - tile;
			prev = tile;
			was_span = span;
		}
	}

	/* ---- shape ---- */

	function before(index) {
		return index > 0 ? tiles[index - 1] : head;
	}

	function after(index) {
		return index + 1 < tiles.len() ? tiles[index + 1] : tail;
	}

	/* Does a bridge or tunnel lead from this tile to the next one in the list? */
	function spanStarts(index) {
		return index < span_at.len() && span_at[index];
	}

	/* A tile that carries a rail piece of this track (bridge and tunnel ends do not). */
	function isPlain(index) {
		return plain_at[index];
	}

	function isStraight(index) {
		return straight_at[index];
	}

	/*
	 * The track cut into stretches one command can build or remove: a bridge or
	 * tunnel, a straight run, or a diagonal run. Each is a table
	 * { span, from, to } with the list indexes of its first and last tile.
	 */
	function stretches() {
		local parts = [];
		local count = tiles.len();
		local index = 0;
		while (index < count) {
			if (spanStarts(index)) {
				parts.append({ span = true, from = index, to = index + 1 });
				index += 2;
				continue;
			}
			local straight = isStraight(index);
			local last = index;
			while (last + 1 < count && !spanStarts(last + 1) && isStraight(last + 1) == straight) last++;
			parts.append({ span = false, from = index, to = last });
			index = last + 1;
		}
		return parts;
	}

	/* Rail distance in tiles; a diagonal step counts 0.7. */
	function length() {
		local total = 0;
		local count = tiles.len();
		for (local index = 0; index < count; index++) {
			if (spanStarts(index)) total += 10 * AIMap.DistanceManhattan(tiles[index], tiles[index + 1]) - 10;
			total += isPlain(index) && !isStraight(index) ? 7 : 10;
		}
		return (total + 5) / 10;
	}

	/*
	 * Height of the rails on each tile of the list. A bridge runs one level
	 * above flat ends; a tunnel runs at the foot of its mouths.
	 */
	function profile() {
		local levels = [];
		foreach (index, tile in tiles) {
			local level = AITile.GetMaxHeight(tile);
			if (!isPlain(index)) {
				if (AITunnel.IsTunnelTile(tile)) level = AITile.GetMinHeight(tile);
				else if (AITile.GetSlope(tile) == AITile.SLOPE_FLAT) level++;
			}
			levels.append(level);
		}
		return levels;
	}

	/*
	 * The largest number of height levels a train of `train_tiles` tiles has under
	 * it while climbing in the direction of travel (either direction on a
	 * two-way track). 0 = flat.
	 */
	function steepest(train_tiles) {
		if (train_tiles in climbs) return climbs[train_tiles];
		local levels = profile();
		local count = levels.len();
		local window = Util.greater(1, train_tiles);
		local worst = 0;
		local two_way = !one_way;
		/* How far along the track each tile lies. */
		local place = array(count, 0);
		for (local index = 1; index < count; index++) place[index] = place[index - 1] + AIMap.DistanceManhattan(tiles[index - 1], tiles[index]);
		/*
		 * The tiles under the train behind `front` form a window that only moves
		 * forward. Of those, `lows` keeps the ones that may still be the lowest
		 * (levels rising towards the end of the list) and `highs` those that may
		 * still be the highest, so the lowest and highest of the window sit at
		 * the head: every tile is looked at once, not once per tile of train.
		 */
		local lows = [];
		local low_head = 0;
		local highs = [];
		local high_head = 0;
		for (local front = 1; front < count; front++) {
			local back = front - 1;
			local level = levels[back];
			local limit = place[front] - window;
			while (lows.len() > low_head && levels[lows.top()] >= level) lows.pop();
			lows.append(back);
			while (place[lows[low_head] + 1] <= limit) low_head++;
			local gain = levels[front] - levels[lows[low_head]];
			if (gain > worst) worst = gain;
			if (two_way) {
				while (highs.len() > high_head && levels[highs.top()] <= level) highs.pop();
				highs.append(back);
				while (place[highs[high_head] + 1] <= limit) high_head++;
				gain = levels[highs[high_head]] - levels[front];
				if (gain > worst) worst = gain;
			}
		}
		climbs[train_tiles] <- worst;
		return worst;
	}

	/* ---- depots ---- */

	/*
	 * Attach a side depot to a straight piece: the first place that works,
	 * looking from the start (or from the end) and skipping `min_offset` tiles.
	 * Returns the depot tile or -1.
	 */
	function buildDepot(from_start, min_offset, journal) {
		local count = tiles.len();
		for (local offset = Util.greater(2, min_offset); offset < count - 2; offset++) {
			local index = from_start ? offset : count - 1 - offset;
			local depot = depotAt(index, journal);
			if (depot != -1) return depot;
		}
		return -1;
	}

	/* Five plain tiles around the index, a lone straight piece on the middle one, no signal or road there. */
	function depotFits(index) {
		for (local near = index - 2; near <= index + 2; near++) {
			if (!isPlain(near)) return false;
		}
		if (!isStraight(index)) return false;
		local tile = tiles[index];
		if (AITile.HasTransportType(tile, AITile.TRANSPORT_ROAD)) return false;
		local pieces = AIRail.GetRailTracks(tile);
		if (pieces != AIRail.RAILTRACK_NE_SW && pieces != AIRail.RAILTRACK_NW_SE) return false;
		if (AIRail.GetSignalType(tile, tiles[index - 1]) != AIRail.SIGNALTYPE_NONE) return false;
		return AIRail.GetSignalType(tile, tiles[index + 1]) == AIRail.SIGNALTYPE_NONE;
	}

	function depotAt(index, journal) {
		if (!depotFits(index)) return -1;
		local tile = tiles[index];
		local heading = Grid.headingTo(tiles[index - 1], tile);
		/* The right-hand side first: on a double line the partner track runs on the left. */
		foreach (side in [Grid.turnRight(heading), Grid.turnLeft(heading)]) {
			local site = Grid.ahead(tile, side);
			if (site == -1 || !Land.free(site) || AITile.HasTransportType(site, AITile.TRANSPORT_ROAD)) continue;
			if (AIMap.DistanceManhattan(site, tiles[index - 2]) == 1) continue;
			if (AIMap.DistanceManhattan(site, tiles[index + 2]) == 1) continue;
			if (placeDepot(site, index, journal)) return site;
		}
		return -1;
	}

	function placeDepot(site, index, journal) {
		local tile = tiles[index];
		local prev = tiles[index - 1];
		local next = tiles[index + 1];
		if (!Act.feasible(function():(site, tile) { return AIRail.BuildRailDepot(site, tile); })) return false;
		local notes = Journal();
		notes.tile(site);
		notes.rail(prev, tile, site);
		notes.rail(next, tile, site);
		local built = Act.build(function():(site, tile) { return AIRail.BuildRailDepot(site, tile); })
			&& Act.build(function():(prev, tile, site) { return AIRail.BuildRail(prev, tile, site); })
			&& Act.build(function():(next, tile, site) { return AIRail.BuildRail(next, tile, site); });
		if (!built) {
			notes.undo();
			return false;
		}
		depots.append([site, tile, prev, next]);
		if (journal != null) journal.absorb(notes);
		return true;
	}

	/* ---- removal ---- */

	/*
	 * Run a command on the track; wait while a train is in the way or a small
	 * fee is missing. The waiting for trains is rationed over a whole remove()
	 * or convertTo() call, so trains that never leave cannot hold the company
	 * up for long.
	 */
	function clear(command) {
		for (local tries = 0; tries < 100; tries++) {
			if (command()) return true;
			local problem = AIError.GetLastError();
			if (problem == AIError.ERR_VEHICLE_IN_THE_WAY) {
				if (--patience < 0) return false;
				AIController.Sleep(3);
			} else if (problem == AIError.ERR_NOT_ENOUGH_CASH) {
				if (!Bank.await(Bank.priced(5000), 30)) return false;
			} else {
				return false;
			}
		}
		return false;
	}

	/*
	 * Take the track off the map: its depots, rails with their signals, bridges
	 * and tunnels. Returns true when nothing is left; when a train would not
	 * move out of the way the rest stays listed and remove() can be called again.
	 */
	function remove() {
		local exec = AIExecMode();
		patience = 100;
		local clean = removeDepots();
		foreach (part in stretches()) {
			if (part.span) {
				if (!removeSpan(tiles[part.from])) clean = false;
				continue;
			}
			local prev = before(part.from);
			local first = tiles[part.from];
			local next = after(part.to);
			clear(function():(prev, first, next) { return AIRail.RemoveRail(prev, first, next); });
			/* A stretch is removed in one go, but pieces with a train on them stay behind. */
			for (local index = part.from; index <= part.to; index++) {
				if (!removePiece(index)) clean = false;
			}
		}
		if (clean) {
			tiles = [];
			shape();
		}
		return clean;
	}

	function removePiece(index) {
		local prev = before(index);
		local tile = tiles[index];
		local next = after(index);
		if (!AIRail.AreTilesConnected(prev, tile, next)) return true;
		if (!AICompany.IsMine(AITile.GetOwner(tile))) return true;
		return clear(function():(prev, tile, next) { return AIRail.RemoveRail(prev, tile, next); });
	}

	function removeSpan(tile) {
		if (!AICompany.IsMine(AITile.GetOwner(tile))) return true;
		if (AIBridge.IsBridgeTile(tile)) return clear(function():(tile) { return AIBridge.RemoveBridge(tile); });
		if (AITunnel.IsTunnelTile(tile)) return clear(function():(tile) { return AITunnel.RemoveTunnel(tile); });
		return true;
	}

	function removeDepots() {
		local left = [];
		foreach (depot in depots) {
			local site = depot[0];
			local tile = depot[1];
			local prev = depot[2];
			local next = depot[3];
			if (AIRail.IsRailDepotTile(site) && AICompany.IsMine(AITile.GetOwner(site))) {
				if (!clear(function():(site) { return AITile.DemolishTile(site); })) {
					left.append(depot);
					continue;
				}
			}
			if (AIRail.AreTilesConnected(prev, tile, site)) {
				clear(function():(prev, tile, site) { return AIRail.RemoveRail(prev, tile, site); });
			}
			if (AIRail.AreTilesConnected(next, tile, site)) {
				clear(function():(next, tile, site) { return AIRail.RemoveRail(next, tile, site); });
			}
		}
		depots = left;
		return left.len() == 0;
	}

	/* ---- rail type ---- */

	/*
	 * Convert the whole track and its depots to another rail type. True when
	 * every tile has the new type afterwards; otherwise call again later.
	 */
	function convertTo(rail_type) {
		local exec = AIExecMode();
		patience = 100;
		foreach (part in stretches()) {
			if (part.span) {
				/* Either end converts the whole bridge or tunnel. */
				convertArea(tiles[part.from], tiles[part.from], rail_type);
			} else if (isStraight(part.from)) {
				convertArea(tiles[part.from], tiles[part.to], rail_type);
			} else {
				for (local index = part.from; index <= part.to; index++) convertArea(tiles[index], tiles[index], rail_type);
			}
		}
		foreach (depot in depots) convertArea(depot[0], depot[0], rail_type);
		foreach (tile in tiles) {
			if (AIRail.GetRailType(tile) != rail_type) return false;
		}
		return true;
	}

	/* Convert a row of tiles; nothing happens where there is nothing to convert. */
	function convertArea(from, to, rail_type) {
		local command = function():(from, to, rail_type) { return AIRail.ConvertRailType(from, to, rail_type); };
		local cost = Act.quote(command);
		if (cost < 0 || !Bank.await(cost + Bank.priced(1000), 60)) return;
		clear(command);
	}

	/* ---- savegame ---- */

	function pack() {
		return { tiles = tiles, head = head, tail = tail, one_way = one_way, depots = depots };
	}

	static function unpack(data) {
		local track = RailTrack(data.tiles, data.head, data.tail, data.one_way);
		track.depots = data.depots;
		return track;
	}
}
