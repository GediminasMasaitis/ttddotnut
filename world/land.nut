/*
 * ttddotnut - world/land.nut
 * Terrain: what can be built where, levelling building sites, rough checks of
 * the ground between two places, and planting trees to please a town.
 *
 * A "vertex" is the north corner of a tile; vertex (x, y) belongs to tile (x, y).
 */

Land <- {
	held = null,           /* tile -> true: sites picked for a construction that is not built yet */
	sea_runs = null,       /* "a:b" -> longest run of sea tiles on the walk from a to b */
	tree_fail = null,      /* Memo: towns where no more trees fit */

	function setup() {
		held = {};
		sea_runs = {};
		tree_fail = Memo();
	}

	/* Keep other searches off these tiles until release(). */
	function hold(tiles) {
		foreach (tile in tiles) held[tile] <- true;
	}

	function release(tiles) {
		foreach (tile in tiles) {
			if (tile in held) delete held[tile];
		}
	}

	function free(tile) {
		return AITile.IsBuildable(tile) && !(tile in held);
	}

	/* Every tile of the rectangle is buildable and not held. */
	function freeRect(origin, size_x, size_y) {
		if (!Grid.inside(Grid.xOf(origin), Grid.yOf(origin))) return false;
		if (!Grid.inside(Grid.xOf(origin) + size_x - 1, Grid.yOf(origin) + size_y - 1)) return false;
		if (!AITile.IsBuildableRectangle(origin, size_x, size_y)) return false;
		if (held.len() == 0) return true;
		for (local dy = 0; dy < size_y; dy++) {
			local row = origin + dy * Grid.width;
			for (local dx = 0; dx < size_x; dx++) {
				if ((row + dx) in held) return false;
			}
		}
		return true;
	}

	function vertexHeight(vertex) {
		return AITile.GetCornerHeight(vertex, AITile.CORNER_N);
	}

	function isFlat(tile) {
		return AITile.GetSlope(tile) == AITile.SLOPE_FLAT;
	}

	function isWater(tile) {
		return AITile.IsWaterTile(tile) || AITile.IsCoastTile(tile);
	}

	/* One of the four tiles meeting at the vertex is water or coast. */
	function vertexWet(vertex) {
		local w = Grid.width;
		return isWater(vertex) || isWater(vertex - 1) || isWater(vertex - w) || isWater(vertex - w - 1);
	}

	function beside(tile, test) {
		for (local heading = 0; heading < 4; heading++) {
			local next = Grid.ahead(tile, heading);
			if (next != -1 && test(next)) return true;
		}
		return false;
	}

	function nearWater(tile) {
		return beside(tile, function(t) { return AITile.IsWaterTile(t) || AITile.IsCoastTile(t); });
	}

	/*
	 * The height a rectangle would be levelled to: the rounded mean of its
	 * vertex heights, at least 1. Returns -1 when some vertex is two or more
	 * steps away, which is ground too rough to be worth it.
	 */
	function levelTarget(origin, size_x, size_y) {
		local total = 0;
		local count = 0;
		local low = 1000;
		local high = -1;
		for (local dy = 0; dy <= size_y; dy++) {
			local row = origin + dy * Grid.width;
			for (local dx = 0; dx <= size_x; dx++) {
				local h = AITile.GetCornerHeight(row + dx, AITile.CORNER_N);
				total += h;
				count++;
				if (h < low) low = h;
				if (h > high) high = h;
			}
		}
		if (high - low > 2) return -1;
		local target = (total * 2 + count) / (count * 2);
		if (target < 1) target = 1;
		if (high - target > 1 || target - low > 1) return -1;
		return target;
	}

	/*
	 * Make a rectangle flat; `target` -1 picks the height. With `dry_run` nothing
	 * is changed and the answer is whether it looks possible. (Without it the
	 * ground is really moved, whatever mode the caller is in.)
	 */
	function level(origin, size_x, size_y, target = -1, dry_run = false) {
		if (target < 0) target = levelTarget(origin, size_x, size_y);
		if (target < 0) return false;
		local x0 = Grid.xOf(origin);
		local y0 = Grid.yOf(origin);
		if (x0 < 3 || y0 < 3 || x0 + size_x > Grid.width - 3 || y0 + size_y > Grid.height - 3) return false;
		for (local dy = 0; dy <= size_y; dy++) {
			local row = origin + dy * Grid.width;
			for (local dx = 0; dx <= size_x; dx++) {
				local vertex = row + dx;
				local h = AITile.GetCornerHeight(vertex, AITile.CORNER_N);
				if (h == target) continue;
				local up = h < target;
				if (vertexWet(vertex) && (up || target == 0)) return false;
				if (!terraform(vertex, up, dry_run)) return false;
			}
		}
		return true;
	}

	/* Raise or lower one vertex by one step, waiting out the terraform limit. */
	function terraform(vertex, up, dry_run = false) {
		local command = up
			? function():(vertex) { return AITile.RaiseTile(vertex, AITile.SLOPE_N); }
			: function():(vertex) { return AITile.LowerTile(vertex, AITile.SLOPE_N); };
		if (dry_run) return Act.feasible(command);
		for (local tries = 0; tries < 20; tries++) {
			if (Act.paid(command)) return true;
			/* Only the per-company terraform rate limit is worth waiting for. */
			if (Act.last_error != AITile.ERR_LIMIT_REACHED) return false;
			AIController.Sleep(100);
		}
		return false;
	}

	/*
	 * Longest run of consecutive sea tiles on a staircase walk from a to b.
	 * A cheap test of whether land vehicles could ever connect the two.
	 */
	function seaRun(a, b) {
		local key = a + ":" + b;
		if (key in sea_runs) return sea_runs[key];
		/* The walk is done on the tile index: what is left along each axis, and the index change of a step. */
		local w = Grid.width;
		local left_x = b % w - a % w;
		local left_y = b / w - a / w;
		local step_x = 1;
		local step_y = w;
		if (left_x < 0) { left_x = -left_x; step_x = -1; }
		if (left_y < 0) { left_y = -left_y; step_y = -w; }
		local tile = a;
		local run = 0;
		local worst = 0;
		while (left_x | left_y) {
			if (left_x >= left_y) { tile += step_x; left_x--; }
			else { tile += step_y; left_y--; }
			if (AITile.IsSeaTile(tile)) {
				if (++run > worst) worst = run;
			} else {
				run = 0;
			}
		}
		sea_runs[key] <- worst;
		return worst;
	}

	/* Could a land route join a and b when it may cross at most `max_run` sea tiles in a row? */
	function joinable(a, b, max_run) {
		return seaRun(a, b) <= max_run || seaRun(b, a) <= max_run;
	}

	/*
	 * Largest height gain between samples taken every 8 tiles, and at b, on
	 * the staircase walk from a to b (the one seaRun() takes tile by tile).
	 *
	 * That walk steps along the axis with more left to go, x when both have
	 * the same. So it first runs straight along the longer axis for `lead`
	 * steps and then takes the two axes in turn, the shorter one first; where
	 * it is after any number of steps follows without walking there.
	 */
	function climb(a, b) {
		local w = Grid.width;
		local x = a % w;
		local y = a / w;
		local span_x = b % w - x;
		local span_y = b / w - y;
		local step_x = span_x > 0 ? 1 : -1;
		local step_y = span_y > 0 ? 1 : -1;
		if (span_x < 0) span_x = -span_x;
		if (span_y < 0) span_y = -span_y;
		local total = span_x + span_y;
		local worst = 0;
		if (total == 0) return worst;
		local along_x = span_x >= span_y;
		local lead = along_x ? span_x - span_y + 1 : span_y - span_x;
		local last = AITile.GetMaxHeight(a);
		local steps = 8;
		while (true) {
			if (steps > total) steps = total;
			local far = steps;      /* tiles gone along the longer axis */
			local near = 0;         /* and along the shorter one */
			if (steps > lead) {
				local turns = steps - lead;
				near = (turns + 1) / 2;
				far = lead + turns / 2;
			}
			local h = along_x
				? AITile.GetMaxHeight((y + step_y * near) * w + x + step_x * far)
				: AITile.GetMaxHeight((y + step_y * far) * w + x + step_x * near);
			if (h - last > worst) worst = h - last;
			last = h;
			if (steps == total) return worst;
			steps += 8;
		}
	}

	/*
	 * Plant trees around a town until the company's rating there reaches
	 * `wanted` (an AITown.TOWN_RATING_* value). Returns whether it does.
	 */
	function pleaseTown(town, wanted) {
		local me = Bank.me;
		local rating = AITown.GetRating(town, me);
		if (rating == AITown.TOWN_RATING_NONE || rating >= wanted) return true;
		if (tree_fail.has(town)) return false;
		local exec = AIExecMode();
		local center = AITown.GetLocation(town);
		for (local round = 0; round < 6; round++) {
			local planted = false;
			for (local by = -19; by < 19; by += 10) {
				for (local bx = -19; bx < 19; bx += 10) {
					local corner = Grid.shift(center, bx, by);
					local far = Grid.shift(center, bx + 9, by + 9);
					if (corner == -1 || far == -1) continue;
					if (AITile.GetTownAuthority(corner) != town && AITile.GetTownAuthority(far) != town) continue;
					if (!Bank.await(Bank.priced(4000), 30)) return false;
					if (AITile.PlantTreeRectangle(corner, 10, 10)) planted = true;
					rating = AITown.GetRating(town, me);
					if (rating == AITown.TOWN_RATING_NONE || rating >= wanted) return true;
				}
			}
			if (!planted) break;
		}
		tree_fail.remember(town, 90);
		return false;
	}
}
