/*
 * ttddotnut - rail/track_search.nut
 * Finds where a new railway track can run between two sets of ports.
 *
 * The search walks the map tile by tile (A* with a greedy heuristic). A step
 * goes to one of the four neighbours; the rail piece on a tile follows from
 * the step into it and the step out of it, so a diagonal is a staircase of
 * alternating steps. A bridge or tunnel is one long step between its two ends.
 *
 * Everything the price of the next step depends on is packed into a "shape"
 * number kept with each search node, so pricing a step is one table lookup:
 *    0..3    arrived going straight; the number is the heading
 *    4..19   on a diagonal: 4 + 4 * latest heading + the heading before it
 *   20..35   the same, but the diagonal began with the latest step
 *   36..39   arrived over a bridge or through a tunnel; 36 + heading
 *   40       on the yard tile behind a goal port: the track is complete
 *
 * A search node is the array [tile, parent node, cost so far, shape, heights]
 * where heights holds the levels of the last three tiles, one byte each.
 *
 * A search can also run backwards, from the ports the trains will arrive at
 * to the ports they leave from. Whatever depends on the direction of travel
 * (the partner's side, which slopes are climbs) is then mirrored.
 *
 * What is known about a tile is cached as one number, its "facts":
 *    bits 0..2   kind (FREE ... BLOCKED, see TrackSearch)
 *    bit  3      off the map
 *    bits 4..6   1 + heading towards which the tile is a plain incline, or 0
 *    bits 8..13  the rail pieces that do not fit the tile's slope
 *    bits 16..   height of the tile's highest corner
 */

TrackGeo <- {
	/* rail piece on a tile entered with heading a and left with heading b: piece[a * 4 + b] */
	piece = null,
	/* the corner that fits beside a corner on the same tile */
	mirror = null,
	/* tile slope that climbs towards each heading */
	incline = null,
	/* tile slope -> 1 + the heading it climbs towards, 0 when it is not a plain incline */
	incline_of = null,
	/* tile slope -> the pieces the game refuses on it (gentle slopes only) */
	unfit = null,

	function setup() {
		if (piece != null) return;
		local x = AIRail.RAILTRACK_NE_SW;
		local y = AIRail.RAILTRACK_NW_SE;
		local upper = AIRail.RAILTRACK_NW_NE;
		local lower = AIRail.RAILTRACK_SW_SE;
		local left = AIRail.RAILTRACK_NW_SW;
		local right = AIRail.RAILTRACK_NE_SE;
		piece = [
			x, lower, 0, left,
			upper, y, left, 0,
			0, right, x, upper,
			right, 0, lower, y
		];
		mirror = {};
		mirror[upper] <- lower;
		mirror[lower] <- upper;
		mirror[left] <- right;
		mirror[right] <- left;
		incline = [AITile.SLOPE_NE, AITile.SLOPE_SE, AITile.SLOPE_SW, AITile.SLOPE_NW];
		incline_of = array(32, 0);
		foreach (heading, slope in incline) incline_of[slope] = heading + 1;
		/* A corner piece cannot lie across the fall line of a slope. */
		unfit = array(32, 0);
		unfit[AITile.SLOPE_W] = upper | lower;
		unfit[AITile.SLOPE_E] = upper | lower;
		unfit[AITile.SLOPE_S] = left | right;
		unfit[AITile.SLOPE_N] = left | right;
		unfit[AITile.SLOPE_SW] = upper | right;
		unfit[AITile.SLOPE_SE] = upper | left;
		unfit[AITile.SLOPE_NW] = lower | right;
		unfit[AITile.SLOPE_NE] = lower | left;
	}
}

class TrackSearch {
	static FREE = 0;        /* plain land: whether a piece fits follows from the slope alone */
	static STEEP = 1;       /* buildable, but every piece has to be test-built */
	static COAST = 2;       /* likewise, and hardly anything fits: no place for a partner track */
	static ROAD = 3;        /* a road that may take a level crossing */
	static SHARED = 4;      /* holds a corner of the partner track; the mirror corner fits */
	static GOAL = 5;        /* the yard tile behind a goal port */
	static BLOCKED = 6;
	static OFF_MAP = 14;    /* BLOCKED with the off-the-map bit */
	static SPAN = 36;       /* first of the four shapes of arriving by bridge or tunnel */
	static DONE = 40;       /* shape of the finishing node */
	static SHAPES = 64;     /* a tile and a shape make one number: tile * SHAPES + shape */
	static GUIDE_STEP = 400;  /* what a tile further from the partner's side adds to the estimate */
	static GUIDE_RINGS = 8;   /* how far from the partner the guide reaches */

	/* what the caller sets before prepare() */
	keep_lane = false;      /* first track of a pair: leave the tiles on its left for the partner */
	both_ways = false;      /* trains run in both directions: climbs count either way */
	reversed = false;       /* searching against the direction of travel */
	weak_engine = false;
	short_spans = false;    /* a signalled track: long bridges and tunnels hold up the trains behind */
	distance = 0;           /* rough length of the link in tiles */
	abort = null;           /* function() -> true to give up */
	guide = null;           /* tile -> extra estimate, pulling a second track beside the first */
	guide_edge = null;      /* the outermost ring of the guide worked out so far */
	guide_ring = 0;         /* its number */
	shared = null;          /* tile -> the corner that may be added to a SHARED tile */
	barred = null;          /* tile -> true: no bridge or tunnel may pass over or under it */

	/* outcome */
	failure = "";           /* "path" or "abort" after run() returned null */
	exhausted = false;      /* nothing left to try: there is no way at all */
	landed = null;          /* the cheapest finishing node made so far, though a cheaper way may still turn up */
	greedy = false;         /* sharpen() was called */
	expansions = 0;         /* nodes expanded by the latest run() */

	info = null;            /* tile -> cached facts */
	held = null;            /* tiles kept for other constructions */
	kept_off = null;        /* tiles shut with forbid() */
	seen = null;            /* tile * 64 + shape -> best cost found so far; -1 once expanded */
	open = null;
	moves = null;           /* shape -> the steps that may follow */
	starts = null;          /* port tile -> port */
	goal_port = null;       /* yard tile behind a goal port -> port tile */
	goal_a = -1;            /* the estimate aims at this tile... */
	goal_b = -1;            /* ...or at this one, when the goal ports lie far apart */
	kind_cost = null;
	cost_turn = 300;
	cost_tight = 1500;
	cost_slope = 100;
	cost_rise = 30;
	est_long = 200;         /* the estimate per tile along the longer axis to the goal... */
	est_short = 68;         /* ...and per tile along the shorter one */
	span_step = 200;        /* long-span surcharge per tile beyond 7 */
	span_far = 400;         /* and beyond 11 */
	max_bridge = 0;
	max_tunnel = 0;
	span_money = 0;         /* the most one bridge or tunnel may cost */
	span_cache = null;      /* tile * 4 + heading -> spans starting there */
	bridge_types = null;    /* span -> fastest bridge type */
	slope_needs_test = false;

	constructor(known = null) {
		TrackGeo.setup();
		info = known != null ? known : {};
		held = Land.held != null ? clone Land.held : {};
		seen = {};
		kept_off = {};
		open = AIPriorityQueue();
		starts = {};
		goal_port = {};
		span_cache = {};
		bridge_types = {};
		slope_needs_test = Rules.read("construction.build_on_slopes", 1) == 0;
	}

	/* ---- setting up ---- */

	/* Fix the prices and limits; call after the options are set and before the ports are added. */
	function prepare() {
		cost_turn = weak_engine ? 100 : 300;
		cost_tight = distance < 40 ? 100 : 1500;
		cost_slope = (weak_engine && (keep_lane || both_ways)) ? 1500 : 100;
		kind_cost = [0, 0, 20, 900, 0];
		span_step = short_spans ? 200 : 10;
		span_far = short_spans ? 400 : 100;
		setSpanLimits();
		buildMoves();
	}

	/* Bridges and tunnels are capped by the game settings and by what the company can pay. */
	function setSpanLimits() {
		local reach = Bank.reach();
		local wealthy = reach > Bank.priced(2000000) || (reach > Bank.priced(500000) && Bank.earns(100000));
		max_bridge = Util.lesser(29, Rules.max_bridge - 1);
		max_tunnel = 0;
		if (wealthy) max_tunnel = 14;
		else if (Bank.earns(100000)) max_tunnel = 11;
		max_tunnel = Util.lesser(max_tunnel, Rules.max_tunnel);
		span_money = Util.greater(reach / 3, Bank.yearNet());
	}

	function buildMoves() {
		moves = array(DONE);
		for (local d = 0; d < 4; d++) {
			local left = (d + 3) & 3;
			local right = (d + 1) & 3;
			moves[d] = [
				move(d, d, d, 100),
				move(d, left, 20 + left * 4 + d, 67),
				move(d, right, 20 + right * 4 + d, 67)
			];
			moves[SPAN + d] = [move(d, d, d, 100)];
			foreach (before in [left, right]) {
				/* On a diagonal: straighten out (the one bend that is charged), or take the next stair. */
				local stair = move(d, before, 4 + before * 4 + d, 67);
				moves[4 + d * 4 + before] = [move(d, d, d, 100 + cost_turn), stair];
				moves[20 + d * 4 + before] = [move(d, d, d, 100 + cost_turn + cost_tight), stair];
			}
		}
	}

	/*
	 * One step: [tile offset, shape after it, cost, piece left behind, offset to the
	 * partner's side, is it a bend, heading, the piece as a bit of the cached tile
	 * facts, and likewise the mirror piece the partner needs on a right-hand bend].
	 */
	function move(heading_in, heading_out, shape, cost) {
		local piece = TrackGeo.piece[heading_in * 4 + heading_out];
		/* The partner shares the tiles where the track bends to the right, as the trains see it. */
		local shares = heading_out == ((heading_in + (reversed ? 3 : 1)) & 3);
		return [Grid.step[heading_out], shape, cost, piece, Grid.step[partnerSide(heading_out)],
			heading_in != heading_out, heading_out, piece << 8, shares ? TrackGeo.mirror[piece] << 8 : 0];
	}

	/* The heading towards the partner track: left of the trains' direction of travel. */
	function partnerSide(heading) {
		return (heading + (reversed ? 1 : 3)) & 3;
	}

	/* A port the track may start from. */
	function addStart(port) {
		local tile = port.tile;
		local heading = Grid.headingTo(port.from, tile);
		if (heading == -1) return;
		info[port.from] <- BLOCKED;
		if (tile in held) delete held[tile];
		if (tile in info) delete info[tile];
		local facts = classify(tile);
		if ((facts & 15) >= GOAL) return;
		starts[tile] <- port;
		local shape = startShape(port.from, heading);
		seen[tile * SHAPES + shape] <- 0;
		open.Insert([tile, null, 0, shape, flatHeights(facts >> 16)], 0);
	}

	/* The heights of a node whose last three tiles are all at one level. */
	function flatHeights(level) {
		return level | (level << 8) | (level << 16);
	}

	/* The yard may hand over on a curve; then the track starts as a diagonal. */
	function startShape(from, heading) {
		if (!AIRail.IsRailTile(from) || AIRail.IsRailStationTile(from)) return heading;
		local pieces = AIRail.GetRailTracks(from);
		for (local before = 0; before < 4; before++) {
			if (before == heading || before == ((heading + 2) & 3)) continue;
			if (pieces == TrackGeo.piece[before * 4 + heading]) return 4 + heading * 4 + before;
		}
		return heading;
	}

	/* A port the track may end at. */
	function addGoal(port) {
		if (Grid.headingTo(port.tile, port.from) == -1) return;
		if (port.tile in held) delete held[port.tile];
		if (port.tile in info) delete info[port.tile];
		info[port.from] <- GOAL;
		goal_port[port.from] <- port.tile;
	}

	/* Aim the estimate: at the goal nearest to the starts, and at a second one if it lies well apart. */
	function aim() {
		local best = -1;
		foreach (from, tile in goal_port) {
			local reach = nearestStart(tile);
			if (best == -1 || reach < best) {
				best = reach;
				goal_a = tile;
			}
		}
		goal_b = -1;
		local apart = 6;
		foreach (from, tile in goal_port) {
			local gap = Grid.manhattan(tile, goal_a);
			if (gap > apart) {
				apart = gap;
				goal_b = tile;
			}
		}
	}

	function nearestStart(tile) {
		local best = 1000000;
		foreach (start, port in starts) best = Util.lesser(best, Grid.manhattan(start, tile));
		return best;
	}

	/* Never lay track on this tile (a bridge may still pass over it). */
	function forbid(tile) {
		kept_off[tile] <- true;
		local base = tile * SHAPES;
		for (local shape = 0; shape < DONE; shape++) seen[base + shape] <- -1;
	}

	/*
	 * How far from its goal a search that failed came to a halt: the distance
	 * from the nearest tile it expanded. Tells a search stopped by a wall far
	 * out from one that could not get through the last few tiles.
	 */
	function shortfall() {
		local best = 1000000;
		local w = Grid.width;
		local gx = goal_a % w;
		local gy = goal_a / w;
		foreach (key, cost in seen) {
			if (cost != -1) continue;
			local tile = key / SHAPES;
			local gap = abs(tile % w - gx) + abs(tile / w - gy);
			if (gap < best && !(tile in kept_off)) best = gap;
		}
		return best;
	}

	/* Override what the cache says about a tile. */
	function mark(tile, kind) {
		local facts = (tile in info) ? info[tile] : classify(tile);
		info[tile] <- (facts & ~0xFFFF) | kind;
	}

	/* ---- looking at the map ---- */

	/* Look a tile up on the map and note its facts. */
	function classify(tile) {
		local facts;
		if (AITile.IsBuildable(tile) && !(tile in held)) {
			local kind = FREE;
			local slope = AITile.GetSlope(tile);
			if (slope != AITile.SLOPE_FLAT) {
				if (AITile.IsCoastTile(tile)) kind = COAST;
				else if (slope >= AITile.SLOPE_STEEP || slope_needs_test) kind = STEEP;
				else kind = (TrackGeo.incline_of[slope] << 4) | (TrackGeo.unfit[slope] << 8);
			}
			/* A lone road stub counts as buildable, yet what may be laid on it is for the game to say. */
			if (AITile.HasTransportType(tile, AITile.TRANSPORT_ROAD)) kind = crossable(tile) ? ROAD : BLOCKED;
			facts = kind | (AITile.GetMaxHeight(tile) << 16);
		} else if (!AIMap.IsValidTile(tile)) {
			facts = OFF_MAP;
		} else {
			local kind = AIRoad.IsRoadTile(tile) && crossable(tile) ? ROAD : BLOCKED;
			facts = kind | (AITile.GetMaxHeight(tile) << 16);
		}
		info[tile] <- facts;
		return facts;
	}

	/*
	 * A plain piece of town road, as far as can be told without trying. Roads
	 * of companies are left alone: a rival's are not ours to touch, and on our
	 * own the trains would run into our lorries.
	 */
	function crossable(tile) {
		if (tile in held) return false;
		if (AITile.IsStationTile(tile) || AIRail.IsLevelCrossingTile(tile)) return false;
		return AITile.GetOwner(tile) == AICompany.COMPANY_INVALID;
	}

	function look(tile) {
		return (tile in info) ? info[tile] : classify(tile);
	}

	/*
	 * The greedy estimate of what is left from a tile: twice the cheapest
	 * conceivable track (100 a tile straight, 134 for a tile of diagonal).
	 */
	function estimate(tile) {
		local w = Grid.width;
		local dx = abs(tile % w - goal_a % w);
		local dy = abs(tile / w - goal_a / w);
		local rest = dx < dy ? dx * est_short + dy * est_long : dy * est_short + dx * est_long;
		if (goal_b != -1) {
			dx = abs(tile % w - goal_b % w);
			dy = abs(tile / w - goal_b / w);
			rest = Util.lesser(rest, dx < dy ? dx * est_short + dy * est_long : dy * est_short + dx * est_long);
		}
		if (guide != null) rest += (tile in guide) ? guide[tile] : offGuide(tile);
		return rest;
	}

	/*
	 * Make the search greedier: the estimate counts `factor` times as much from
	 * now on, and what is waiting to be expanded is put in the new order. A
	 * search that has to pay dearly somewhere on every way (a crowded yard
	 * front, say) would otherwise look at half the map for a cheaper way
	 * before it accepts that.
	 */
	function sharpen(factor) {
		greedy = true;
		est_long *= factor;
		est_short *= factor;
		local waiting = open;
		open = AIPriorityQueue();
		while (true) {
			local node = waiting.Pop();
			if (node == null) break;
			local shape = node[3];
			if (seen[node[0] * SHAPES + shape] != node[2]) continue;
			open.Insert(node, shape == DONE ? node[2] : node[2] + estimate(node[0]));
		}
	}

	/* ---- the guide: what pulls a second track beside the first ---- */

	/*
	 * Start the guide from the lane, the tiles where the partner track would
	 * like its twin. The guide is worth 0 on the lane and GUIDE_STEP more for
	 * every tile further away. Only the innermost rings are worked out now;
	 * the rest follows if the search ever looks that far.
	 */
	function startGuide(lane) {
		guide = {};
		foreach (tile in lane) guide[tile] <- 0;
		guide_edge = lane;
		guide_ring = 0;
		growGuide(3);
	}

	function growGuide(rings) {
		local guide = this.guide;
		local east = Grid.step[0];
		local south = Grid.step[1];
		local west = Grid.step[2];
		local north = Grid.step[3];
		while (guide_ring < rings) {
			guide_ring++;
			local value = guide_ring * GUIDE_STEP;
			local edge = [];
			foreach (tile in guide_edge) {
				local near = tile + east;
				if (!(near in guide)) {
					guide[near] <- value;
					edge.append(near);
				}
				near = tile + south;
				if (!(near in guide)) {
					guide[near] <- value;
					edge.append(near);
				}
				near = tile + west;
				if (!(near in guide)) {
					guide[near] <- value;
					edge.append(near);
				}
				near = tile + north;
				if (!(near in guide)) {
					guide[near] <- value;
					edge.append(near);
				}
			}
			guide_edge = edge;
		}
	}

	/* The guide's worth of a tile it does not hold yet: work out more rings; a tile in none of them is far off. */
	function offGuide(tile) {
		/* One ring at a time, and no further than the tile asked about: a ring is as long as the whole track. */
		while (guide_ring < GUIDE_RINGS) {
			growGuide(guide_ring + 1);
			if (tile in guide) return guide[tile];
		}
		return (tile in guide) ? guide[tile] : GUIDE_STEP * (GUIDE_RINGS + 1);
	}

	/* ---- the search ---- */

	/*
	 * Expand up to `budget` more nodes. Returns the finishing node, or null
	 * with `failure` set. The loop is written flat and keeps its numbers in
	 * locals (a literal costs the interpreter an extra instruction every time
	 * it is used): this is where the company's time goes.
	 */
	function run(budget) {
		local test = AITestMode();
		aim();
		expansions = 0;
		if (goal_a == -1 || open.IsEmpty()) {
			exhausted = true;
			failure = "path";
			return null;
		}
		local open = this.open;
		local seen = this.seen;
		local info = this.info;
		local moves = this.moves;
		local kind_cost = this.kind_cost;
		local shared = this.shared;
		local goal_port = this.goal_port;
		local guide = this.guide;
		local keep_lane = this.keep_lane;
		/* which height changes are climbs: 0 rising ones, 1 both, 2 falling ones */
		local climb_mode = both_ways ? 1 : (reversed ? 2 : 0);
		local cost_slope = this.cost_slope;
		local cost_rise = this.cost_rise;
		local spans_on = max_bridge >= 2 || max_tunnel >= 2;
		local w = Grid.width;
		local ax = goal_a % w;
		local ay = goal_a / w;
		local two_goals = goal_b != -1;
		local bx = two_goals ? goal_b % w : 0;
		local by = two_goals ? goal_b / w : 0;
		local until_pulse = 50;
		local allowance = budget;

		/* the layout of the tile facts, of the shapes and of the heights of a node */
		local kind_bits = 15;
		local level_shift = 16;
		local incline_bits = 0x70;
		local road = ROAD;
		local partner_corner = SHARED;
		local goal = GOAL;              /* this kind and those above it cannot be entered */
		local lane_limit = STEEP;       /* kinds above this leave no room for a partner track */
		local shapes = SHAPES;
		local done = DONE;
		local span_arrival = SPAN;
		local low_byte = 255;
		local one_byte = 8;
		local three_bytes = 0xFFFFFF;
		/* the fields of a node and of a step */
		local n_tile = 0;
		local n_parent = 1;
		local n_cost = 2;
		local n_shape = 3;
		local n_heights = 4;
		local s_offset = 0;
		local s_shape = 1;
		local s_cost = 2;
		local s_piece = 3;
		local s_side = 4;
		local s_bend = 5;
		local s_heading = 6;
		local s_fit = 7;
		local s_mirror = 8;
		/* prices */
		local zero = 0;
		local closed = -1;
		local falling = 2;
		local double_rise = 2;
		local wrap_up = 200;
		local lane_fine = 3000;         /* the partner has to leave the track's side... */
		local lane_more = 300;          /* ...and stays away for another step */
		local lane_flag = 0x1000000;    /* in the heights of a node: no room for the partner at its last step */
		local est_long = this.est_long;
		local est_short = this.est_short;

		while (true) {
			if (budget <= zero) {
				expansions = allowance;
				/* Out of time: a way that was found is taken as it is. */
				if (landed != null) return landed;
				failure = "path";
				return null;
			}
			local node = open.Pop();
			if (node == null) break;
			local cur = node[n_tile];
			local shape = node[n_shape];
			local cost_here = node[n_cost];
			/* Skip entries overtaken by a cheaper way to the same tile and shape. */
			local own_key = cur * shapes + shape;
			if (seen[own_key] != cost_here) continue;
			if (shape == done) {
				expansions = allowance - budget;
				return node;
			}
			seen[own_key] = closed;
			budget--;
			if (--until_pulse == zero) {
				until_pulse = 50;
				Duty.pulse();
				if (abort != null && abort()) {
					expansions = allowance - budget;
					failure = "abort";
					return null;
				}
			}

			local facts = info[cur];
			local kind = facts & kind_bits;
			local heights = node[n_heights];
			local level_here = heights & low_byte;
			local level_back = (heights >> level_shift) & low_byte;
			local carried = (heights << one_byte) & three_bytes;
			local options = moves[shape];
			/* Fresh off a bridge or out of a tunnel: no bend towards the partner yet, or its twin span has no way on. */
			local off_span = keep_lane && node[n_parent] != null && node[n_parent][n_shape] >= span_arrival;
			foreach (step in options) {
				local next = cur + step[s_offset];
				local next_facts = (next in info) ? info[next] : classify(next);
				local next_kind = next_facts & kind_bits;
				if (next_kind >= goal) {
					if (next_kind == goal && (next in goal_port) && goal_port[next] == cur && arrive(node, step, kind) && greedy && budget > wrap_up) {
						/* A greedy search that has a way in hand only looks around a little longer for a better one. */
						allowance -= budget - wrap_up;
						budget = wrap_up;
					}
					continue;
				}
				local next_shape = step[s_shape];
				local key = next * shapes + next_shape;
				local cost = cost_here + step[s_cost] + kind_cost[next_kind];
				if ((key in seen) && seen[key] <= cost) continue;

				/* May the piece this step leaves behind lie on the current tile? */
				if (facts & step[s_fit]) continue;
				if (kind) {
					if (kind == partner_corner && shared[cur] != step[s_piece]) continue;
					if (kind == road && step[s_bend]) continue;
					if (!AIRail.BuildRailTrack(cur, step[s_piece])) continue;
				}

				local level = next_facts >> level_shift;
				local climb = level - level_back;
				if (climb_mode && (climb_mode == falling || climb < zero)) climb = -climb;
				if (climb >= double_rise) cost += cost_slope;
				else if (level != level_here) cost += cost_rise;

				if (keep_lane) {
					local beside = next + step[s_side];
					local shut = (((beside in info) ? info[beside] : classify(beside)) & kind_bits) > lane_limit;
					if (!shut && step[s_bend]) {
						/* On a bend to the right the partner shares this tile and needs the mirror piece to fit. */
						beside = cur + step[s_side];
						local lane = (beside in info) ? info[beside] : classify(beside);
						local mirror = step[s_mirror];
						shut = (lane & kind_bits) > lane_limit || (facts & mirror) || (mirror && (lane & step[s_fit])) || (off_span && !mirror);
					}
					if (shut) {
						cost += (heights & lane_flag) ? lane_more : lane_fine;
						level = level | lane_flag;
					}
					if ((key in seen) && seen[key] <= cost) continue;
				}
				seen[key] <- cost;

				local dx = abs(next % w - ax);
				local dy = abs(next / w - ay);
				local rest = dx < dy ? dx * est_short + dy * est_long : dy * est_short + dx * est_long;
				if (two_goals) {
					dx = abs(next % w - bx);
					dy = abs(next / w - by);
					local other = dx < dy ? dx * est_short + dy * est_long : dy * est_short + dx * est_long;
					if (other < rest) rest = other;
				}
				if (guide != null) rest += (next in guide) ? guide[next] : offGuide(next);
				open.Insert([next, node, cost, next_shape, carried | level], cost + rest);
			}

			/* A bridge or tunnel starts where the way straight on is shut, drops, or enters a hillside. */
			if (spans_on && shape < span_arrival) {
				local straight = options[zero];
				local ahead = info[cur + straight[s_offset]];
				if ((ahead & kind_bits) > lane_limit || (ahead >> level_shift) < (facts >> level_shift) || (facts & incline_bits)) {
					offerSpans(node, straight[s_heading], facts);
				}
			}
		}
		expansions = allowance - budget;
		exhausted = true;
		failure = "path";
		return null;
	}

	/* The last step, from a goal port onto the yard tile behind it. True when it gave a finishing node. */
	function arrive(node, step, kind) {
		local cur = node[0];
		local piece = step[3];
		if ((info[cur] & step[7]) != 0) return false;
		if (kind == SHARED && shared[cur] != piece) return false;
		if (kind != FREE && !AIRail.BuildRailTrack(cur, piece)) return false;
		local cost = node[2] + step[2];
		/* A bend on the port tile ends on the yard's straight: charge it as a finished bend. */
		local arrived_straight = node[3] < 4 || node[3] >= SPAN;
		if (step[5]) cost += cost_turn + (arrived_straight ? cost_tight : 0);
		local yard = cur + step[0];
		local key = yard * SHAPES + DONE;
		if ((key in seen) && seen[key] <= cost) return false;
		seen[key] <- cost;
		local finish = [yard, node, cost, DONE, 0];
		open.Insert(finish, cost);
		if (landed == null || cost < landed[2]) landed = finish;
		return true;
	}

	/* ---- bridges and tunnels ---- */

	function offerSpans(node, heading, facts) {
		local cur = node[0];
		local slot = cur * 4 + heading;
		local spans;
		if (slot in span_cache) {
			spans = span_cache[slot];
		} else {
			spans = findSpans(cur, heading, facts);
			span_cache[slot] <- spans;
		}
		local shape = SPAN + heading;
		local base = node[2];
		/* A span begun right after a bend towards the partner leaves the partner's twin span unreachable. */
		local came = node[3];
		if (keep_lane && came >= 4 && came < SPAN && heading == partnerSide((came - 4) & 3)) base += 3000;
		foreach (span in spans) {
			local end = span[0];
			local key = end * SHAPES + shape;
			local cost = base + span[1];
			if ((key in seen) && seen[key] <= cost) continue;
			seen[key] <- cost;
			/* The sixth field marks a tunnel; only nodes that arrive by a span have it. */
			open.Insert([end, node, cost, shape, flatHeights(span[2]), span[3]], cost + estimate(end));
		}
	}

	/* Spans from a tile along a heading, as [far end, cost, level at the far end, is it a tunnel]. */
	function findSpans(cur, heading, facts) {
		local spans = [];
		if ((facts & 15) > STEEP) return spans;
		if (max_tunnel >= 2 && ((facts >> 4) & 7) == heading + 1) addTunnel(spans, cur, heading, facts);
		addBridges(spans, cur, heading, facts);
		return spans;
	}

	/*
	 * Bridges are offered to the first landing place behind something worth
	 * crossing, and to the first one behind the next such thing, no more.
	 */
	function addBridges(spans, cur, heading, facts) {
		/*
		 * Second only to run() in what it costs: most scans meet something to
		 * cross and then go on to the longest bridge without finding a landing.
		 * So this loop, too, keeps what it needs in locals and looks tiles up
		 * in place, and it ends where the game would refuse every longer bridge.
		 */
		/* The game puts no bridge head on a tile that rises towards the bridge. */
		local incline = (facts >> 4) & 7;
		if (incline == heading + 1) return;
		local offset = Grid.step[heading];
		local info = this.info;
		local barred = this.barred != null ? this.barred : {};
		local longest = max_bridge;
		local kind_bits = 15;
		local off_map = 8;
		local level_shift = 16;
		local too_steep = STEEP;
		local no_scan = 12;         /* with nothing to cross this near, no bridge starts here */
		local level = facts >> level_shift;
		local low = level - 1;      /* a landing lies between these levels... */
		local high = level + 1;
		local deep = level - 2;     /* ...and ground this low is worth crossing */
		/* No bridge passes over ground higher than its head's base: the top of the start tile, or its foot where it falls away under the bridge. */
		local deck = incline == ((heading + 2) & 3) + 1 ? low : level;
		local obstacles = 0;
		local served = 0;
		local offered = 0;
		local below = cur;
		for (local n = 2; n <= longest; n++) {
			below += offset;
			if (below in barred) return;
			local under = (below in info) ? info[below] : classify(below);
			if (under & off_map) return;
			local under_level = under >> level_shift;
			if (under_level > deck) return;
			if ((under & kind_bits) > too_steep || under_level <= deep) obstacles++;
			if (!obstacles) {
				if (n > no_scan) return;
				continue;
			}
			if (obstacles == served) continue;
			local end = below + offset;
			local landing = (end in info) ? info[end] : classify(end);
			if ((landing & kind_bits) > too_steep) continue;
			local landing_level = landing >> level_shift;
			if (landing_level < low || landing_level > high) continue;
			local cost = bridgeCost(cur, end, n, heading);
			if (cost < 0) continue;
			spans.append([end, cost, landing_level, false]);
			served = obstacles;
			if (++offered == 2) return;
		}
	}

	function bridgeCost(cur, end, span, heading) {
		local type = bridgeType(span);
		if (type == -1) return -1;
		local costs = AIAccounting();
		if (!AIBridge.BuildBridge(AIVehicle.VT_RAIL, type, cur, end)) return -1;
		if (costs.GetCosts() > span_money) return -1;
		local cost = 200 * span;
		if (span >= 7) cost += (span - 6) * span_step;
		if (span >= 11) cost += (span - 10) * span_far;
		if (keep_lane && !bridgeFitsBeside(cur, end, type, heading)) cost += 3000;
		return cost;
	}

	/* Can the partner track cross in the same way, one tile to the side? */
	function bridgeFitsBeside(cur, end, type, heading) {
		local side = Grid.step[partnerSide(heading)];
		if ((look(cur + side) & 15) > STEEP || (look(end + side) & 15) > STEEP) return false;
		if (barred != null) {
			for (local under = cur + side; under != end + side; under += Grid.step[heading]) {
				if (under in barred) return false;
			}
		}
		return AIBridge.BuildBridge(AIVehicle.VT_RAIL, type, cur + side, end + side);
	}

	/* The fastest bridge for a span, or -1. */
	function bridgeType(span) {
		if (span in bridge_types) return bridge_types[span];
		local list = AIBridgeList_Length(span + 1);
		local type = -1;
		if (!list.IsEmpty()) {
			list.Valuate(AIBridge.GetMaxSpeed);
			list.Sort(AIList.SORT_BY_VALUE, false);
			type = list.Begin();
		}
		bridge_types[span] <- type;
		return type;
	}

	/* A tunnel straight into the hillside the track is facing. */
	function addTunnel(spans, cur, heading, facts) {
		if ((facts & 15) != FREE) return;
		local end = AITunnel.GetOtherTunnelEnd(cur);
		if (!AIMap.IsValidTile(end)) return;
		local span = AIMap.DistanceManhattan(cur, end);
		if (span < 2 || span >= max_tunnel) return;
		if (end != cur + span * Grid.step[heading]) return;
		if (AITunnel.GetOtherTunnelEnd(end) != cur) return;
		local landing = look(end);
		if ((landing & 15) != FREE) return;
		if (barred != null) {
			for (local inside = cur + Grid.step[heading]; inside != end; inside += Grid.step[heading]) {
				if (inside in barred) return;
			}
		}
		local costs = AIAccounting();
		if (!AITunnel.BuildTunnel(AIVehicle.VT_RAIL, cur)) return;
		if (costs.GetCosts() > span_money) return;
		local cost = 100 * span;
		if (span > 7) cost += (span - 7) * span_step;
		if (span > 11) cost += (span - 10) * (short_spans ? 300 : 100);
		if (keep_lane && !tunnelFitsBeside(cur, end, heading)) cost += 3000;
		spans.append([end, cost, landing >> 16, true]);
	}

	function tunnelFitsBeside(cur, end, heading) {
		local side = Grid.step[partnerSide(heading)];
		if ((look(cur + side) & 15) != FREE) return false;
		if (AITunnel.GetOtherTunnelEnd(cur + side) != end + side) return false;
		return AITunnel.BuildTunnel(AIVehicle.VT_RAIL, cur + side);
	}

	/* ---- the result ---- */

	/*
	 * The found track as { tiles, head, tail, tunnels }: the tiles in the order
	 * the trains will run over them, the yard tiles before the first and after
	 * the last, and the tiles where a tunnel (not a bridge) begins.
	 * Null when the track would run over one of its own tiles twice.
	 */
	function trace(node) {
		local tiles = [];
		local used = {};
		local tunnels = {};
		for (local n = node[1]; n != null; n = n[1]) {
			if (n[0] in used) return null;
			used[n[0]] <- true;
			tiles.append(n[0]);
			/* A tunnel is noted at its end nearer to where the trains come from. */
			if (n[3] >= SPAN && n[5]) tunnels[reversed ? n[0] : n[1][0]] <- true;
		}
		local search_start = starts[tiles[tiles.len() - 1]].from;
		if (reversed) return { tiles = tiles, head = node[0], tail = search_start, tunnels = tunnels };
		tiles.reverse();
		return { tiles = tiles, head = search_start, tail = node[0], tunnels = tunnels };
	}
}
