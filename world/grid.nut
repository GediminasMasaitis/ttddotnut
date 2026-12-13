/*
 * ttddotnut - world/grid.nut
 * Tile arithmetic. A tile is the game's tile index (y * width + x).
 *
 * Headings are the four axis directions, numbered clockwise:
 *   0 = towards -x (north-east)   1 = towards +y (south-east)
 *   2 = towards +x (south-west)   3 = towards -y (north-west)
 */

Grid <- {
	width = 0,
	height = 0,
	/* tile index change for one step along each heading */
	step = null,
	/* x / y change for one step along each heading */
	step_x = [-1, 0, 1, 0],
	step_y = [0, 1, 0, -1],

	function setup() {
		width = AIMap.GetMapSizeX();
		height = AIMap.GetMapSizeY();
		step = [-1, width, 1, -width];
	}

	function xOf(tile) { return tile % width; }
	function yOf(tile) { return tile / width; }

	function at(x, y) { return y * width + x; }

	/* Inside the playable map (the outermost ring of tiles is void or edge). */
	function inside(x, y) {
		return x >= 1 && y >= 1 && x < width - 1 && y < height - 1;
	}

	function insideTile(tile) {
		if (tile < 0 || tile >= width * height) return false;
		return inside(tile % width, tile / width);
	}

	/* The tile `count` steps from `tile` along `heading`, or -1 when off the map. */
	function ahead(tile, heading, count = 1) {
		local x = tile % width + step_x[heading] * count;
		local y = tile / width + step_y[heading] * count;
		if (!inside(x, y)) return -1;
		return y * width + x;
	}

	/* Move by an (dx, dy) offset; -1 when off the map. */
	function shift(tile, dx, dy) {
		local x = tile % width + dx;
		local y = tile / width + dy;
		if (!inside(x, y)) return -1;
		return y * width + x;
	}

	function reverse(heading) { return (heading + 2) & 3; }
	function turnRight(heading) { return (heading + 1) & 3; }
	function turnLeft(heading) { return (heading + 3) & 3; }

	/* True for headings running along the x axis. */
	function alongX(heading) { return (heading & 1) == 0; }

	/* Heading from tile a to an axis-aligned tile b; -1 when not aligned or equal. */
	function headingTo(a, b) {
		local dx = b % width - a % width;
		local dy = b / width - a / width;
		if (dy == 0) {
			if (dx < 0) return 0;
			if (dx > 0) return 2;
		} else if (dx == 0) {
			return dy > 0 ? 1 : 3;
		}
		return -1;
	}

	/* The heading that best matches the direction from a to b. */
	function roughHeading(a, b) {
		local dx = b % width - a % width;
		local dy = b / width - a / width;
		if (abs(dx) >= abs(dy)) return dx < 0 ? 0 : 2;
		return dy > 0 ? 1 : 3;
	}

	function manhattan(a, b) {
		return abs(a % width - b % width) + abs(a / width - b / width);
	}

	/* Longest axis distance; what a diagonal-capable vehicle roughly covers. */
	function chebyshev(a, b) {
		local dx = abs(a % width - b % width);
		local dy = abs(a / width - b / width);
		return dx > dy ? dx : dy;
	}

	/*
	 * Length of the shortest rail-like route from a to b in tile units:
	 * the diagonal part counts 0.71 per tile travelled on each axis.
	 */
	function railLength(a, b) {
		local dx = abs(a % width - b % width);
		local dy = abs(a / width - b / width);
		local diagonal = dx < dy ? dx : dy;
		local straight = dx + dy - 2 * diagonal;
		return straight + (diagonal * 1.4142).tointeger();
	}

	/* Call visit(tile) for every tile in the rectangle whose top corner is `origin`. */
	function eachInRect(origin, size_x, size_y, visit) {
		for (local dy = 0; dy < size_y; dy++) {
			local row = origin + dy * width;
			for (local dx = 0; dx < size_x; dx++) visit(row + dx);
		}
	}

	/* An AITileList holding the rectangle, clipped to the map. */
	function rectList(origin, size_x, size_y) {
		local list = AITileList();
		local x0 = Util.clamp(origin % width, 1, width - 2);
		local y0 = Util.clamp(origin / width, 1, height - 2);
		local x1 = Util.clamp(origin % width + size_x - 1, 1, width - 2);
		local y1 = Util.clamp(origin / width + size_y - 1, 1, height - 2);
		list.AddRectangle(y0 * width + x0, y1 * width + x1);
		return list;
	}

	/* An AITileList of all tiles within `radius` (square) of `center`. */
	function aroundList(center, radius) {
		local x = center % width;
		local y = center / width;
		local list = AITileList();
		local x0 = Util.clamp(x - radius, 1, width - 2);
		local y0 = Util.clamp(y - radius, 1, height - 2);
		local x1 = Util.clamp(x + radius, 1, width - 2);
		local y1 = Util.clamp(y + radius, 1, height - 2);
		list.AddRectangle(y0 * width + x0, y1 * width + x1);
		return list;
	}

	function text(tile) {
		return (tile % width) + ":" + (tile / width);
	}
}
