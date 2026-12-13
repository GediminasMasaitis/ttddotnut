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
	queue = null;
	cheapest = null;           /* tile -> lowest cost queued so far */
	goal = -1;

	constructor() {
		barred = {};
	}

	/* The tiles from `start` to `goal_tile` in driving order, or null. */
	function run(start, goal_tile) {
		local test = AITestMode();
		goal = goal_tile;
		tiles = [start];
		parents = [-1];
		costs = [0];
		cheapest = {};
		queue = AIPriorityQueue();
		queue.Insert(0, 0);
		expanded = 0;
		local closed = {};
		foreach (tile, _ in barred) closed[tile] <- true;
		if (start in closed) delete closed[start];

		while (!queue.IsEmpty()) {
			local node = queue.Pop();
			local tile = tiles[node];
			if (tile in closed) continue;
			closed[tile] <- true;
			if (tile == goal) {
				local path = trace(node);
				return path;
			}
			if (++expanded > budget) return null;
			if ((expanded & 127) == 0) Duty.pulse();
			expand(node, tile, closed);
		}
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

	function offer(tile, via, cost) {
		if (tile in cheapest && cheapest[tile] <= cost) return;
		cheapest[tile] <- cost;
		local node = tiles.len();
		tiles.append(tile);
		parents.append(via);
		costs.append(cost);
		queue.Insert(node, cost + pull * AIMap.DistanceManhattan(tile, goal));
	}

	function expand(node, tile, closed) {
		local via = parents[node];
		local from = via == -1 ? -1 : tiles[via];
		local came = from == -1 ? -1 : Grid.headingTo(from, tile);
		local leapt = from != -1 && AIMap.DistanceManhattan(from, tile) > 1;
		local spent = costs[node];

		/* On the end of a bridge or tunnel the only ways on are across it or straight off it. */
		local far = farEnd(tile);
		if (far != -1) {
			if (far != from && !(far in closed)) offer(far, node, spent + ROAD * AIMap.DistanceManhattan(tile, far));
			if (from != -1 && !leapt) return;
		}

		/* What does not change from one neighbour to the next is looked up once. */
		local step = Grid.step;
		local goal = this.goal;
		local may_build = this.may_build;
		local bend_matters = null;      /* see canLay(); found out for the first neighbour that needs new road */
		for (local heading = 0; heading < 4; heading++) {
			if (leapt && heading != came) continue;
			local next = tile + step[heading];
			if (next in closed) continue;
			local cost;
			if (AIRoad.AreRoadTilesConnected(tile, next)) {
				cost = ROAD;
				if (next != goal && AITile.IsStationTile(next)) cost += STATION;
			} else {
				if (!may_build) continue;
				if (bend_matters == null) bend_matters = from != -1 && !leapt && AITile.GetSlope(tile) != AITile.SLOPE_FLAT;
				if (!canLay(tile, from, next, bend_matters)) {
					if (heading == came && !leapt) leap(node, tile, heading, next, spent, closed);
					continue;
				}
				cost = FRESH;
				if (AITile.HasTreeOnTile(next)) cost += TREES;
			}
			if (came != -1 && heading != came) cost += TURN;
			if (AITile.GetSlope(next) != AITile.SLOPE_FLAT) cost += SLOPE;
			offer(next, node, spent + cost);
		}
	}

	/* The other end when `tile` is the end of a road bridge or tunnel, else -1. */
	function farEnd(tile) {
		local far = -1;
		if (AIBridge.IsBridgeTile(tile)) far = AIBridge.GetOtherBridgeEnd(tile);
		else if (AITunnel.IsTunnelTile(tile)) far = AITunnel.GetOtherTunnelEnd(tile);
		else return -1;
		if (!AIMap.IsValidTile(far) || !AITile.HasTransportType(tile, AITile.TRANSPORT_ROAD)) return -1;
		return far;
	}

	/*
	 * May a new piece of road join `tile` and `next`, given the path came from
	 * `from`? `bend_matters` tells that the path drove onto `tile` and `tile`
	 * slopes: only then does the game have a say about the pieces meeting there.
	 */
	function canLay(tile, from, next, bend_matters) {
		/* Never a new level crossing: trains and lorries do not mix. */
		if (AIRail.IsRailTile(next)) return false;
		if (bend_matters && AIRoad.CanBuildConnectedRoadPartsHere(tile, from, next) == 0) return false;
		if (AIRoad.BuildRoad(tile, next)) return true;
		return AIError.GetLastError() == AIError.ERR_ALREADY_BUILT;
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
		offer(landing, node, spent + SPAN_FIXED + rate * AIMap.DistanceManhattan(tile, landing));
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
