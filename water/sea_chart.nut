/*
 * ttddotnut - water/sea_chart.nut
 * The sea chart: which stretches of open sea hang together, and how far a
 * ship has to sail from one to another.
 *
 * The map is cut into cells of CELL x CELL tiles. A cell is "open" when every
 * tile in it is plain sea. Two open cells that share an edge are certainly
 * connected, so a group of open cells joined that way (a "sea") never claims a
 * link that is not there; a strait too narrow to hold a cell is simply not
 * seen, which costs a route at worst. Cells are looked at and seas are
 * labelled only when somebody asks, and the answers are kept. The void rim
 * of the map is left out of its cells, so the sea along the edge counts.
 */

SeaChart <- {
	CELL = 4,
	SEARCH_LIMIT = 4000,   /* cells a sailing-length search may expand */
	cols = 0,
	rows = 0,
	state = null,          /* per cell: -1 not looked at yet, 0 land or shore, 1 open sea */
	sea = null,            /* per cell: 0 not labelled, else the id of the sea it is part of */
	seas = 0,              /* seas labelled so far */
	labelling = false,     /* a sea is being labelled right now */
	lengths = null,        /* pair of cells -> { length, limit } of the search between them */
	step_x = [1, -1, 0, 0, 1, 1, -1, -1],
	step_y = [0, 0, 1, -1, 1, -1, 1, -1],

	function setup() {
		cols = Grid.width / CELL;
		rows = Grid.height / CELL;
		state = array(cols * rows, -1);
		sea = array(cols * rows, 0);
		seas = 0;
		labelling = false;
		lengths = {};
	}

	function cellOf(tile) {
		return (tile / Grid.width / CELL) * cols + (tile % Grid.width) / CELL;
	}

	/* The northernmost tile of a cell. */
	function cornerOf(cell) {
		return (cell / cols) * CELL * Grid.width + (cell % cols) * CELL;
	}

	/* Is every tile of the cell plain sea? (The void rim of the map does not count, nor does a ship depot.) */
	function isOpen(cell) {
		local known = state[cell];
		if (known >= 0) return known == 1;
		local x = (cell % cols) * CELL;
		local y = (cell / cols) * CELL;
		local x0 = x < 1 ? 1 : x;
		local y0 = y < 1 ? 1 : y;
		local x1 = Util.lesser(x + CELL - 1, Grid.width - 2);
		local y1 = Util.lesser(y + CELL - 1, Grid.height - 2);
		local corner = y0 * Grid.width + x0;
		local far = y1 * Grid.width + x1;
		local open = false;
		if (AITile.IsWaterTile(corner) && AITile.IsWaterTile(far)) {
			local tiles = AITileList();
			tiles.AddRectangle(corner, far);
			tiles.Valuate(AITile.IsSeaTile);
			tiles.KeepValue(0);
			/* A ship depot in the cell leaves room to sail around it. */
			tiles.Valuate(AIMarine.IsWaterDepotTile);
			tiles.KeepValue(0);
			open = tiles.IsEmpty();
		}
		state[cell] = open ? 1 : 0;
		return open;
	}

	/*
	 * Is the cell still open? Things get built on the sea (oil rigs, docks,
	 * buoys), so a cell about to be relied on is looked at again. A sea is
	 * not split up over it: a cell is small beside a sea.
	 */
	function stillOpen(cell) {
		if (state[cell] != 1) return false;
		state[cell] = -1;
		if (isOpen(cell)) return true;
		sea[cell] = 0;
		return false;
	}

	/* The id of the sea an open cell belongs to; 0 for a cell that is not open sea. */
	function seaOf(cell) {
		if (sea[cell] != 0) return sea[cell];
		if (labelling || !isOpen(cell)) return 0;
		return label(cell);
	}

	/* Give every open cell that can be reached from `start` the same new id. */
	function label(start) {
		labelling = true;
		local id = ++seas;
		local queue = [start];
		local last_row = cols * (rows - 1);
		sea[start] = id;
		for (local head = 0; head < queue.len(); head++) {
			local cell = queue[head];
			local x = cell % cols;
			if (x > 0) claim(cell - 1, id, queue);
			if (x < cols - 1) claim(cell + 1, id, queue);
			if (cell >= cols) claim(cell - cols, id, queue);
			if (cell < last_row) claim(cell + cols, id, queue);
			if ((head & 127) == 127) Duty.pulse();
		}
		labelling = false;
		return id;
	}

	function claim(cell, id, queue) {
		if (sea[cell] != 0 || !isOpen(cell)) return;
		sea[cell] = id;
		queue.append(cell);
	}

	/*
	 * Walk straight over sea tiles from `tile` along `heading`, at most `reach`
	 * tiles. Returns [cell, tiles walked] for the first open cell met, or null.
	 */
	function openAhead(tile, heading, reach) {
		for (local walked = 0; walked < reach; walked++) {
			if (tile == -1 || !AITile.IsSeaTile(tile)) return null;
			local cell = cellOf(tile);
			if (isOpen(cell) && stillOpen(cell)) return [cell, walked];
			tile = Grid.ahead(tile, heading);
		}
		return null;
	}

	/* The open cell nearest to `tile` among the cells up to `reach` cells away, or -1. */
	function openNear(tile, reach) {
		local home = cellOf(tile);
		local hx = home % cols;
		local hy = home / cols;
		local best = -1;
		local best_gap = 1000;
		for (local dy = -reach; dy <= reach; dy++) {
			local y = hy + dy;
			if (y < 0 || y >= rows) continue;
			for (local dx = -reach; dx <= reach; dx++) {
				local x = hx + dx;
				local gap = abs(dx) + abs(dy);
				if (x < 0 || x >= cols || gap >= best_gap) continue;
				if (!isOpen(y * cols + x) || !stillOpen(y * cols + x)) continue;
				best = y * cols + x;
				best_gap = gap;
			}
		}
		return best;
	}

	/* Tiles between the centres of two cells when sailing straight, diagonals included. */
	function directLength(from, to) {
		local dx = abs(from % cols - to % cols);
		local dy = abs(from / cols - to / cols);
		local straight = dx > dy ? dx : dy;
		local slant = dx > dy ? dy : dx;
		return (10 * straight + 4 * slant) * CELL / 10;
	}

	/*
	 * Shortest sailing length in tiles between two open cells of the same sea,
	 * or -1 when it would exceed `limit` tiles. Searches are remembered: the
	 * same two cells are asked about for every cargo and in both directions.
	 */
	function sailLength(from, to, limit) {
		if (from == to) return 0;
		local slot = from < to ? from * cols * rows + to : to * cols * rows + from;
		if (slot in lengths) {
			local known = lengths[slot];
			if (known.length >= 0) return known.length <= limit ? known.length : -1;
			if (known.limit >= limit) return -1;
		}
		local found = search(from, to, limit);
		lengths[slot] <- { length = found, limit = limit };
		return found;
	}

	/*
	 * A best-first search over the cell grid (a diagonal step counts 1.4
	 * cells). Returns the length in tiles, or -1 when it would exceed `limit`
	 * or the search runs out of patience.
	 */
	function search(from, to, limit) {
		local id = sea[from];
		if (id == 0 || sea[to] != id) return -1;
		local tx = to % cols;
		local ty = to / cols;
		local ceiling = limit * 10 / CELL;
		local cost = {};
		local frontier = AIPriorityQueue();
		cost[from] <- 0;
		frontier.Insert(from, 0);
		for (local expanded = 0; expanded < SEARCH_LIMIT && !frontier.IsEmpty(); expanded++) {
			local cell = frontier.Pop();
			local so_far = cost[cell];
			if (cell == to) return so_far * CELL / 10;
			if ((expanded & 255) == 255) Duty.pulse();
			local x = cell % cols;
			local y = cell / cols;
			for (local i = 0; i < 8; i++) {
				local nx = x + step_x[i];
				local ny = y + step_y[i];
				if (nx < 0 || ny < 0 || nx >= cols || ny >= rows) continue;
				local next = ny * cols + nx;
				if (sea[next] != id) continue;
				local price = so_far + 10;
				if (i >= 4) {
					/* No cutting across the corner of a land cell. */
					if (sea[y * cols + nx] != id || sea[ny * cols + x] != id) continue;
					price += 4;
				}
				if (next in cost && cost[next] <= price) continue;
				local dx = abs(nx - tx);
				local dy = abs(ny - ty);
				local total = price + (dx > dy ? 10 * dx + 4 * dy : 10 * dy + 4 * dx);
				if (total > ceiling) continue;
				cost[next] <- price;
				frontier.Insert(next, total);
			}
		}
		return -1;
	}

	/* Is there sea worth speaking of? A sparse sample of the map answers it once. */
	function anySea() {
		local step_tiles = Util.greater(4, Grid.width / 32);
		local step_rows = Util.greater(4, Grid.height / 32);
		local sample = AITileList();
		for (local y = step_rows / 2; y < Grid.height; y += step_rows) {
			for (local x = step_tiles / 2; x < Grid.width; x += step_tiles) sample.AddTile(Grid.at(x, y));
		}
		sample.Valuate(AITile.IsSeaTile);
		sample.KeepValue(1);
		return !sample.IsEmpty();
	}
}
