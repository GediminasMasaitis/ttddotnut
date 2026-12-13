/*
 * ttddotnut - road/road_path.nut
 * Finding a way for road vehicles from one tile to another.
 *
 * RoadSearch is an A* over tiles in which driving on road that exists is a
 * cheap step and laying new road, a bridge or a tunnel a dear one; the game
 * itself (build commands in test mode) says what can be built. With building
 * switched off it only walks the roads that are there, which is much cheaper
 * per tile and answers "are these two already joined?".
 *
 * RoadPath wraps the searches the rest of the road code asks for.
 */

class RoadSearch {
	static ROAD = 40;          /* a step on existing road */
	static FRESH = 100;        /* a step that needs new road */
	static TURN = 20;
	static SLOPE = 25;         /* stepping onto a sloped tile */
	static TREES = 20;         /* felling trees angers the nearest town */
	static STATION = 400;      /* driving through somebody's stop */
	static BRIDGE = 160;       /* per tile of a new bridge */
	static TUNNEL = 180;       /* per tile of a new tunnel */
	static SPAN_FIXED = 150;   /* on top, for any new bridge or tunnel */

	may_build = true;
	budget = 4000;             /* tiles that may be expanded */
	pull = 80;                 /* estimated cost per tile still to go */
	max_span = 10;             /* longest new bridge or tunnel, in tiles */
	speed = 0;                 /* top speed of the vehicles, for choosing bridges */
	barred = null;             /* tile -> true: not to be used */
	expanded = 0;

	tiles = null;              /* node -> tile */
	parents = null;            /* node -> node it was reached from */
	costs = null;              /* node -> cost from the start */
	arrive = null;             /* node -> the heading it was reached with, +4 by a bridge or tunnel, +8 on sloped ground; -1 for the start */
	queue = null;
	cheapest = null;           /* tile -> lowest cost queued so far */
	goal = -1;

	constructor() {
		barred = {};
	}

	/*
	 * The tiles from `start` to `goal_tile` in driving order, or null. As in
	 * the track search, the loop is written flat and keeps what it uses in
	 * locals: a call for every tile and every neighbour cost a third of the
	 * search. A node also remembers how it was reached, which the pricing of
	 * the steps out of it would otherwise have to work out again.
	 */
	function run(start, goal_tile) {
		local test = AITestMode();
		goal = goal_tile;
		tiles = [start];
		parents = [-1];
		costs = [0];
		arrive = [-1];
		cheapest = {};
		queue = AIPriorityQueue();
		queue.Insert(0, 0);
		expanded = 0;
		local closed = {};
		foreach (tile, _ in barred) closed[tile] <- true;
		if (start in closed) delete closed[start];

		local queue = this.queue;
		local tiles = this.tiles;
		local parents = this.parents;
		local costs = this.costs;
		local arrive = this.arrive;
		local cheapest = this.cheapest;
		local goal = goal_tile;
		local budget = this.budget;
		local pull = this.pull;
		local may_build = this.may_build;
		local step = Grid.step;
		local road_api = AIRoad;
		local tile_api = AITile;
		local map_api = AIMap;
		local rail_api = AIRail;
		local bridge_api = AIBridge;
		local tunnel_api = AITunnel;
		local error_api = AIError;
		local flat = AITile.SLOPE_FLAT;
		local already = AIError.ERR_ALREADY_BUILT;
		local c_road = ROAD;
		local c_fresh = FRESH;
		local c_turn = TURN;
		local c_slope = SLOPE;
		local c_trees = TREES;
		local c_station = STATION;
		local none = -1;
		local zero = 0;
		local heading_bits = 3;
		local leap_bit = 4;
		local slope_bit = 8;
		local pulse_mask = 127;
		local count = 0;

		while (true) {
			local node = queue.Pop();
			if (node == null) break;
			local tile = tiles[node];
			if (tile in closed) continue;
			closed[tile] <- true;
			if (tile == goal) {
				expanded = count;
				return trace(node);
			}
			if (++count > budget) {
				expanded = count;
				return null;
			}
			if ((count & pulse_mask) == zero) {
				expanded = count;
				Duty.pulse();
			}

			local code = arrive[node];
			local spent = costs[node];
			local from = none;
			local came = none;
			local leapt = false;
			local sloped = false;
			if (code != none) {
				from = tiles[parents[node]];
				came = code & heading_bits;
				leapt = (code & leap_bit) != zero;
				sloped = (code & slope_bit) != zero;
			}

			/* On the end of a bridge or tunnel the only ways on are across it or straight off it. */
			local far = none;
			if (bridge_api.IsBridgeTile(tile)) far = bridge_api.GetOtherBridgeEnd(tile);
			else if (tunnel_api.IsTunnelTile(tile)) far = tunnel_api.GetOtherTunnelEnd(tile);
			if (far != none) {
				if (!map_api.IsValidTile(far) || !tile_api.HasTransportType(tile, tile_api.TRANSPORT_ROAD)) far = none;
			}
			if (far != none) {
				if (far != from && !(far in closed)) offer(far, node, spent + ROAD * map_api.DistanceManhattan(tile, far), Grid.headingTo(tile, far) | leap_bit);
				if (from != none && !leapt) continue;
			}

			/*
			 * Whether the path drove onto this tile and the tile slopes: only then
			 * does the game have a say about new road meeting the old there. Found
			 * out for the first neighbour that needs new road.
			 */
			local bend = null;
			foreach (heading, offset in step) {
				if (leapt && heading != came) continue;
				local next = tile + offset;
				if (next in closed) continue;
				local cost;
				if (road_api.AreRoadTilesConnected(tile, next)) {
					cost = c_road;
					if (next != goal && tile_api.IsStationTile(next)) cost += c_station;
				} else {
					if (!may_build) continue;
					if (bend == null) bend = from != none && !leapt && sloped;
					/* May a new piece of road join the two tiles? Never by a new level crossing: trains and lorries do not mix. */
					local fits;
					if (rail_api.IsRailTile(next)) fits = false;
					else if (bend && road_api.CanBuildConnectedRoadPartsHere(tile, from, next) == zero) fits = false;
					else if (road_api.BuildRoad(tile, next)) fits = true;
					else fits = error_api.GetLastError() == already;
					if (!fits) {
						if (heading == came && !leapt) leap(node, tile, heading, next, spent, closed);
						continue;
					}
					cost = c_fresh;
					if (tile_api.HasTreeOnTile(next)) cost += c_trees;
				}
				if (came != none && heading != came) cost += c_turn;
				local reached = heading;
				if (tile_api.GetSlope(next) != flat) {
					cost += c_slope;
					reached = heading | slope_bit;
				}
				cost += spent;
				if (next in cheapest && cheapest[next] <= cost) continue;
				cheapest[next] <- cost;
				local id = tiles.len();
				tiles.append(next);
				parents.append(node);
				costs.append(cost);
				arrive.append(reached);
				queue.Insert(id, cost + pull * map_api.DistanceManhattan(next, goal));
			}
		}
		expanded = count;
		return null;
	}

	function trace(node) {
		local path = [];
		while (node != -1) {
			path.append(tiles[node]);
			node = parents[node];
		}
		path.reverse();
		return path;
	}

	/* Queue the far end of a bridge or tunnel; run() queues the steps to neighbours itself. */
	function offer(tile, via, cost, reached) {
		if (tile in cheapest && cheapest[tile] <= cost) return;
		cheapest[tile] <- cost;
		local node = tiles.len();
		tiles.append(tile);
		parents.append(via);
		costs.append(cost);
		arrive.append(reached);
		queue.Insert(node, cost + pull * AIMap.DistanceManhattan(tile, goal));
	}

	/* The way straight on is shut: see whether a bridge or a tunnel gets across. */
	function leap(node, tile, heading, next, spent, closed) {
		if (AIRoad.IsRoadTile(tile)) return;
		local landing = -1;
		local rate = BRIDGE;
		if (AITile.IsWaterTile(next) || AIRail.IsRailTile(next)) {
			landing = bridgeLanding(tile, heading);
		} else if (facesUphill(tile, heading)) {
			landing = tunnelExit(tile, heading);
			rate = TUNNEL;
		}
		if (landing == -1 || landing in closed || landing == goal) return;
		offer(landing, node, spent + SPAN_FIXED + rate * AIMap.DistanceManhattan(tile, landing), heading | 4);
	}

	function bridgeLanding(tile, heading) {
		local tries = 0;
		for (local length = 2; length <= max_span; length++) {
			local landing = Grid.ahead(tile, heading, length);
			if (landing == -1) return -1;
			if (AITile.IsWaterTile(landing) || AIRail.IsRailTile(landing)) continue;
			local kind = RoadPath.bridgeKind(length + 1, speed);
			if (kind == -1) return -1;
			if (AIBridge.BuildBridge(AIVehicle.VT_ROAD, kind, tile, landing)) return landing;
			if (++tries >= 3) return -1;
		}
		return -1;
	}

	/* Is `tile` a plain incline that rises in the direction of travel? */
	function facesUphill(tile, heading) {
		local slope = AITile.GetSlope(tile);
		if (slope == AITile.SLOPE_NE) return heading == 0;
		if (slope == AITile.SLOPE_SE) return heading == 1;
		if (slope == AITile.SLOPE_SW) return heading == 2;
		if (slope == AITile.SLOPE_NW) return heading == 3;
		return false;
	}

	function tunnelExit(tile, heading) {
		local landing = AITunnel.GetOtherTunnelEnd(tile);
		if (!AIMap.IsValidTile(landing) || Grid.headingTo(tile, landing) != heading) return -1;
		local length = AIMap.DistanceManhattan(tile, landing);
		if (length < 2 || length > max_span) return -1;
		if (!AITunnel.BuildTunnel(AIVehicle.VT_ROAD, tile)) return -1;
		return landing;
	}
}

RoadPath <- {
	PULL_WIDE = 80,            /* per tile to go: below the cost of new road, the search fans out */
	PULL_STRAIGHT = 220,       /* per tile to go: far above it, the search makes a beeline */

	bridge_kinds = null,       /* "length:speed" -> bridge type */

	function setup() {
		bridge_kinds = {};
	}

	/* The cheapest bridge of a length that does not slow the vehicles; else the fastest. */
	function bridgeKind(length, speed) {
		local slot = length + ":" + speed;
		if (slot in bridge_kinds) return bridge_kinds[slot];
		local kinds = AIBridgeList_Length(length);
		local best = -1;
		local best_price = 0;
		local fastest = -1;
		local fastest_speed = -1;
		foreach (kind, _ in kinds) {
			local limit = AIBridge.GetMaxSpeed(kind);
			if (limit > fastest_speed) {
				fastest_speed = limit;
				fastest = kind;
			}
			if (limit < speed) continue;
			local price = AIBridge.GetPrice(kind, length);
			if (best == -1 || price < best_price) {
				best = kind;
				best_price = price;
			}
		}
		if (best == -1) best = fastest;
		bridge_kinds[slot] <- best;
		return best;
	}

	/* Tiles a search may look at for a trip of `distance` tiles. */
	function budgetFor(distance) {
		return 600 + 80 * distance;
	}

	/* A way along roads that exist already, or null. */
	function alongRoads(from, to) {
		local search = RoadSearch();
		search.may_build = false;
		search.pull = RoadSearch.ROAD;
		search.budget = 400 + 20 * AIMap.DistanceManhattan(from, to);
		return search.run(from, to);
	}

	/*
	 * A way that may need new road. The first attempt rates the tiles still
	 * to go below the price of new road, so it looks some way to either side
	 * for road that exists and takes it when that is cheaper; when it runs
	 * out of budget a second one heads straight for the goal. `barred` holds
	 * tiles that proved unusable.
	 */
	function plan(from, to, speed, barred) {
		local distance = AIMap.DistanceManhattan(from, to);
		foreach (pull in [PULL_WIDE, PULL_STRAIGHT]) {
			local search = RoadSearch();
			search.pull = pull;
			search.speed = speed;
			search.budget = budgetFor(distance);
			search.max_span = Director.rich() ? 20 : 10;
			foreach (tile, _ in barred) search.barred[tile] <- true;
			local path = search.run(from, to);
			Log.debug("road search: " + search.expanded + " of " + search.budget + " tiles looked at, "
				+ (path == null ? "no way" : length(path) + " tiles long") + " for " + distance + " apart");
			if (path != null) return path;
			if (search.expanded <= search.budget) return null;
		}
		return null;
	}

	/* Tiles a vehicle covers along a path (bridges and tunnels are single steps in it). */
	function length(path) {
		local total = 0;
		for (local i = 1; i < path.len(); i++) total += AIMap.DistanceManhattan(path[i - 1], path[i]);
		return total;
	}

	/* Is a path acceptably direct for the two tiles it joins? */
	function direct(path) {
		local distance = AIMap.DistanceManhattan(path[0], path[path.len() - 1]);
		return length(path) <= 2 * distance + (distance > 40 ? 0 : 20);
	}
}
