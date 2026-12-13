/*
 * ttddotnut - rail/track_works.nut
 * RailWorks: finds and builds railway track between yards.
 *
 * A port is a table { tile, from }: `from` is a yard tile that holds the end
 * of existing track or a platform, `tile` is its neighbour where new track
 * begins. Trains keep right, so on a double line every track has its partner
 * on the left.
 *
 *   RailWorks.single(a_ports, b_ports, options)  one two-way track, no signals
 *   RailWorks.twin(src, dst, options)            two one-way tracks side by side
 *
 * Both return null on failure with RailWorks.last_failure set to "path",
 * "money" or "abort", and leave nothing on the map then.
 */

RailWorks <- {
	last_failure = "",
	/*
	 * Figures of the latest call, for the log: nodes expanded (in all, and by
	 * the searches for a second track), searches won from the far end, ticks
	 * spent searching and building. After a search for a single or a first
	 * track failed: how many tiles short of its goal it came to a halt, and
	 * which end ("start" or "goal") turned out to be walled in, if one did.
	 */
	last_stats = null,

	/* ---- public ---- */

	/* One bidirectional track from any port of a_ports to any port of b_ports. */
	function single(a_ports, b_ports, options = null) {
		local job = begin(options);
		local banned = [];
		for (local attempt = 0; attempt < 3; attempt++) {
			local plan = search(job, a_ports, b_ports, { both_ways = true, banned = banned }, job.known);
			if (plan == null) break;
			if (lay(job, plan, banned)) return finish(job, plan.track);
			if (last_failure != "") break;
			retreat(job);
		}
		return finish(job, null);
	}

	/*
	 * A double line: `out` from one of src.departs to one of dst.arrives and
	 * `back` from one of dst.departs to one of src.arrives, each signalled
	 * one-way. Both tracks are found before anything is built, so a line whose
	 * second track has no room costs time but no money.
	 */
	function twin(src, dst, options = null) {
		local job = begin(options);
		/*
		 * The first track stays out of the ground the second needs to get to
		 * and from its ports, and does not bridge over the yards.
		 */
		local keep_off = [];
		foreach (port in src.arrives) reservePort(keep_off, port, true);
		foreach (port in dst.departs) reservePort(keep_off, port, false);
		local barred = {};
		foreach (tile in keep_off) barred[tile] <- true;
		foreach (ports in [src.arrives, src.departs, dst.arrives, dst.departs]) {
			foreach (port in ports) {
				barred[port.tile] <- true;
				barred[port.from] <- true;
			}
		}
		local banned_out = [];
		local banned_back = [];
		for (local attempt = 0; attempt < 3; attempt++) {
			local out = search(job, src.departs, dst.arrives, { keep_lane = true, keep_off = keep_off, barred = barred, banned = banned_out }, job.known);
			if (out == null) break;
			local tiles = out.track.tiles;
			local starts = portsNear(dst.departs, tiles[tiles.len() - 1]);
			local goals = portsNear(src.arrives, tiles[0]);
			/* The second search works on a copy of the map notes: it marks the first track in them. */
			local back = search(job, starts, goals, { partner = out.track, banned = banned_back }, clone job.known);
			if (back == null && last_failure == "path") {
				/* No room beside the first track all the way: let the second bridge over it where it must. */
				last_failure = "";
				back = search(job, starts, goals, { partner = out.track, banned = banned_back, may_cross = true }, clone job.known);
			}
			if (back == null) break;
			if (lay(job, out, banned_out) && lay(job, back, banned_back)) {
				return finish(job, { out = out.track, back = back.track });
			}
			if (last_failure != "") break;
			retreat(job);
		}
		return finish(job, null);
	}

	/* ---- one call ---- */

	function begin(options) {
		last_failure = "";
		last_stats = { expansions = 0, second_expansions = 0, backward_wins = 0, search_ticks = 0, build_ticks = 0, shortfall = 0, dead_end = "" };
		local job = {
			effort = 1,
			weak_engine = false,
			abort = null,
			journal = Act.begin(),
			outer_journal = null,
			known = {}          /* what the searches of this call learnt about the map */
		};
		if (options == null) return job;
		if ("effort" in options) job.effort = options.effort;
		if ("weak_engine" in options) job.weak_engine = options.weak_engine;
		if ("abort" in options) job.abort = options.abort;
		if ("journal" in options) job.outer_journal = options.journal;
		return job;
	}

	/* Close the call: hand the built pieces to the caller's journal, or take them off the map. */
	function finish(job, result) {
		if (result == null) {
			Act.abort(job.journal);
			if (last_failure == "") last_failure = "path";
			return null;
		}
		if (job.outer_journal != null) {
			job.outer_journal.absorb(job.journal);
			Act.drop(job.journal);
		} else {
			Act.commit(job.journal);
		}
		return result;
	}

	/* Laying failed part-way: clear the map again and forget what was learnt about it. */
	function retreat(job) {
		job.journal.undo();
		job.known = {};
	}

	/*
	 * The apron of a port of the other direction: four tiles out from the port
	 * and three wide, on the side away from this direction's own port (left of
	 * an arrival port, right of a departure port, looking out of the yard).
	 * With it clear the second track can always swing away from its port, even
	 * where the first one comes round in front of it.
	 */
	function reservePort(keep_off, port, leftwards) {
		local out = Grid.headingTo(port.from, port.tile);
		local away = leftwards ? Grid.turnLeft(out) : Grid.turnRight(out);
		for (local ahead = 0; ahead < 4; ahead++) {
			for (local across = 0; across < 3; across++) {
				local tile = Grid.ahead(port.tile, out, ahead);
				if (tile != -1 && across > 0) tile = Grid.ahead(tile, away, across);
				if (tile != -1) keep_off.append(tile);
			}
		}
	}

	/* The ports of a list that lie next to a tile of the partner track (all of them when none is close). */
	function portsNear(ports, tile) {
		local best = -1;
		foreach (port in ports) {
			local gap = Grid.manhattan(port.tile, tile);
			if (best == -1 || gap < best) best = gap;
		}
		local near = [];
		foreach (port in ports) {
			if (Grid.manhattan(port.tile, tile) <= best + 1) near.append(port);
		}
		return near;
	}

	/*
	 * Find one track. `wish` may hold: both_ways, keep_lane, keep_off and
	 * banned (tiles to stay off), partner (the planned track to run beside),
	 * may_cross (bridges over the partner are allowed).
	 * Returns { track, tunnels } with the track not built yet, or null with
	 * last_failure set.
	 */
	function search(job, starts, goals, wish, known) {
		local distance = spread(starts, goals);
		local started = AIController.GetTick();
		/* Beside its partner a track is found quickly or not at all, whatever the caller's patience. */
		local effort = ("partner" in wish) ? 0.4 : job.effort;
		local found = searchBothWays(job, starts, goals, wish, known, distance, budget(distance, effort));
		last_stats.search_ticks += AIController.GetTick() - started;
		if (found == null) {
			if (last_failure == "") last_failure = "path";
			return null;
		}
		return { track = RailTrack(found.tiles, found.head, found.tail, !("both_ways" in wish)), tunnels = found.tunnels };
	}

	/*
	 * Search from both ends in turns, with `total` nodes to expand between
	 * them. Trouble next to one end makes a search from the far end wander all
	 * over the map before it faces it, while the search that starts in the
	 * trouble is past it at once; and an end that is walled in is found out
	 * quickly. The forward search goes first, with a quarter of the nodes and
	 * the usual care, because most links are easy. A link that takes more is
	 * a hard one, where any way is welcome: from then on both searches are
	 * greedy and take the first way they find.
	 */
	function searchBothWays(job, starts, goals, wish, known, distance, total) {
		local finders = [newFinder(job, starts, goals, wish, known, false, distance), null];
		local slice = total / 4;
		local turn = 0;
		for (local spent = 0; spent < total; turn = 1 - turn) {
			if (finders[turn] == null) {
				finders[0].sharpen(3);
				finders[turn] = newFinder(job, goals, starts, wish, clone known, true, distance);
				finders[turn].sharpen(3);
			}
			local finder = finders[turn];
			local found = runFinder(finder, Util.lesser(slice, total - spent));
			if ("partner" in wish) last_stats.second_expansions += finder.expansions;
			if (found != null) {
				last_stats.backward_wins += turn;
				return found;
			}
			if (last_failure != "") return null;
			if (finder.exhausted) {
				/* Nothing left to try from this end: it is shut in, and no budget would help. */
				if (!("partner" in wish)) last_stats.dead_end = turn == 0 ? "start" : "goal";
				return null;
			}
			spent += finder.expansions;
			slice = total / 8;
		}
		if (!("partner" in wish)) last_stats.shortfall = finders[0].shortfall();
		return null;
	}

	function newFinder(job, starts, goals, wish, known, reversed, distance) {
		local finder = TrackSearch(known);
		finder.weak_engine = job.weak_engine;
		finder.abort = job.abort;
		finder.reversed = reversed;
		finder.both_ways = "both_ways" in wish;
		finder.keep_lane = "keep_lane" in wish;
		finder.short_spans = !finder.both_ways;
		finder.distance = distance;
		if ("partner" in wish) guideAlong(finder, wish.partner, "may_cross" in wish);
		if ("barred" in wish) finder.barred = wish.barred;
		finder.prepare();
		foreach (port in starts) finder.addStart(port);
		foreach (port in goals) finder.addGoal(port);
		if ("keep_off" in wish) {
			foreach (tile in wish.keep_off) finder.forbid(tile);
		}
		foreach (tile in wish.banned) finder.forbid(tile);
		return finder;
	}

	/* Let a search expand up to `nodes` more nodes; the found track or null. */
	function runFinder(finder, nodes) {
		local node = finder.run(nodes);
		last_stats.expansions += finder.expansions;
		if (node == null) {
			if (finder.failure == "abort") last_failure = "abort";
			return null;
		}
		local found = finder.trace(node);
		if (found == null) {
			Log.debug("the track found crosses itself");
			last_failure = "path";
		}
		return found;
	}

	/*
	 * Build a planned track. False when it could not be finished: for lack of
	 * money (last_failure is set), or because a tile turned out unusable (it is
	 * added to `banned` for the next search).
	 */
	function lay(job, plan, banned) {
		local started = AIController.GetTick();
		local problem = TrackLayer.lay(plan.track, plan.tunnels, job.journal);
		last_stats.build_ticks += AIController.GetTick() - started;
		if (problem == null) return true;
		if (problem.reason == "money") {
			last_failure = "money";
		} else {
			Log.debug("laying track failed at " + Grid.text(problem.tile) + ": " + Act.errorText());
			banned.append(problem.tile);
		}
		return false;
	}

	/* Shortest distance between a start port and a goal port. */
	function spread(starts, goals) {
		local best = -1;
		foreach (a in starts) {
			foreach (b in goals) {
				local gap = Grid.manhattan(a.tile, b.tile);
				if (best == -1 || gap < best) best = gap;
			}
		}
		return Util.greater(best, 0);
	}

	/*
	 * How many nodes a search may expand: it grows with the distance, within
	 * limits. Easy links need a few nodes per tile of distance; a search that
	 * fails uses up all of this, about a game day per 2500 nodes.
	 */
	function budget(distance, effort) {
		local nodes = 60 * Util.clamp(distance, 40, 300);
		return (nodes * effort).tointeger();
	}

	/* ---- the second track of a pair ---- */

	/*
	 * Prepare a search for the partner of a planned track: the planned track's
	 * tiles are shut, except that the corners where it turns right can take the
	 * partner's mirror corner if the ground allows; and a field around the lane
	 * on its left pulls the search along it. The partner may not be bridged or
	 * tunnelled across; with `may_cross` only its own bridges and tunnels are
	 * out of bounds for that.
	 */
	function guideAlong(finder, partner, may_cross) {
		local tiles = partner.tiles;
		local count = tiles.len();
		local lane = {};
		finder.shared = {};
		finder.barred = {};
		for (local index = 0; index < count; index++) {
			local tile = tiles[index];
			local facts = finder.look(tile);
			finder.mark(tile, TrackSearch.BLOCKED);
			if (!partner.isPlain(index)) continue;
			if (!may_cross) finder.barred[tile] <- true;
			local heading_in = Grid.headingTo(partner.before(index), tile);
			local heading_out = Grid.headingTo(tile, partner.after(index));
			lane[tile + Grid.step[Grid.turnLeft(heading_in)]] <- true;
			lane[tile + Grid.step[Grid.turnLeft(heading_out)]] <- true;
			if (heading_out != Grid.turnRight(heading_in)) continue;
			local mirror = TrackGeo.mirror[TrackGeo.piece[heading_in * 4 + heading_out]];
			if ((facts & 15) != TrackSearch.FREE || (facts & (mirror << 8)) != 0) continue;
			finder.mark(tile, TrackSearch.SHARED);
			finder.shared[tile] <- mirror;
			lane[tile] <- true;
		}
		addSpanLanes(finder, lane, partner);
		/* The partner's own tiles are no place for the twin, the corners it can share excepted. */
		foreach (tile in tiles) {
			if ((tile in lane) && !(tile in finder.shared)) delete lane[tile];
		}
		finder.startGuide(Util.keysOf(lane));
	}

	/*
	 * Beside a bridge or tunnel the lane runs along its whole length, and the
	 * ground it spans is shut: the partner must not slip through underneath.
	 */
	function addSpanLanes(finder, lane, partner) {
		local tiles = partner.tiles;
		for (local index = 0; index + 1 < tiles.len(); index++) {
			if (!partner.spanStarts(index)) continue;
			local heading = Grid.headingTo(tiles[index], tiles[index + 1]);
			local side = Grid.step[Grid.turnLeft(heading)];
			local last = tiles[index + 1];
			for (local tile = tiles[index]; tile != last; tile += Grid.step[heading]) {
				lane[tile + side] <- true;
				finder.mark(tile, TrackSearch.BLOCKED);
				finder.barred[tile] <- true;
			}
			lane[last + side] <- true;
			finder.barred[last] <- true;
		}
	}
}

/*
 * TrackLayer puts a found track on the map: bridges and tunnels first (they
 * are what can still go wrong), then the rails stretch by stretch, then the
 * signals.
 */
TrackLayer <- {
	/*
	 * `tunnels` holds the tiles where a tunnel begins; every other long step is a bridge.
	 * Returns null on success, else { reason = "money" | "blocked", tile }.
	 */
	function lay(track, tunnels, notes) {
		local exec = AIExecMode();
		local parts = track.stretches();
		foreach (part in parts) part.tunnel <- part.span && (track.tiles[part.from] in tunnels);
		local price = quote(track, parts);
		if (price.cost < 0) return { reason = "blocked", tile = price.tile };
		/* Borrow once for the whole track rather than before every piece. */
		local signals = track.one_way ? track.tiles.len() / 4 * AIRail.GetBuildCost(AIRail.GetCurrentRailType(), AIRail.BT_SIGNAL) : 0;
		if (Bank.beyondMeans(price.cost) || !Bank.await(price.cost + signals + Bank.priced(2000), 90)) {
			return { reason = "money", tile = -1 };
		}
		foreach (part in parts) {
			if (part.span && !buildSpan(track, part, notes)) return failed(track.tiles[part.from]);
		}
		foreach (part in parts) {
			if (!part.span && !buildRun(track, part, notes)) return failed(firstBadTile(track, part));
		}
		if (track.one_way) signal(track, notes);
		return null;
	}

	function failed(tile) {
		local reason = Act.last_error == AIError.ERR_NOT_ENOUGH_CASH ? "money" : "blocked";
		return { reason = reason, tile = tile };
	}

	/*
	 * What the whole track costs, measured in test mode: { cost, tile }, with
	 * cost -1 and the offending tile when a part cannot be built.
	 */
	function quote(track, parts) {
		local test = AITestMode();
		local costs = AIAccounting();
		foreach (part in parts) {
			local ok = part.span ? spanCommand(track, part)() : runCommand(track, part)();
			if (ok) continue;
			local problem = AIError.GetLastError();
			/* A road vehicle on a crossing-to-be is a matter of waiting, which the building does. */
			if (problem == AIError.ERR_ALREADY_BUILT || problem == AIError.ERR_NOT_ENOUGH_CASH
				|| problem == AIError.ERR_VEHICLE_IN_THE_WAY) continue;
			Act.last_error = problem;
			return { cost = -1, tile = part.span ? track.tiles[part.from] : firstBadTile(track, part) };
		}
		return { cost = costs.GetCosts(), tile = -1 };
	}

	function runCommand(track, part) {
		local prev = track.before(part.from);
		local first = track.tiles[part.from];
		local next = track.after(part.to);
		return function():(prev, first, next) { return AIRail.BuildRail(prev, first, next); };
	}

	/* A whole straight or diagonal run goes down with one command. */
	function buildRun(track, part, notes) {
		notes.rail(track.before(part.from), track.tiles[part.from], track.after(part.to));
		if (!Act.build(runCommand(track, part)) && Act.last_error != AIError.ERR_ALREADY_BUILT) return false;
		local last = part.to;
		if (AIRail.AreTilesConnected(track.before(last), track.tiles[last], track.after(last))) return true;
		Act.last_error = AIError.ERR_UNKNOWN;
		return false;
	}

	/* The first tile of a run whose piece the game refuses. */
	function firstBadTile(track, part) {
		local test = AITestMode();
		for (local index = part.from; index <= part.to; index++) {
			local tile = track.tiles[index];
			if (AIRail.AreTilesConnected(track.before(index), tile, track.after(index))) continue;
			if (!AIRail.BuildRail(track.before(index), tile, track.after(index))) return tile;
		}
		return track.tiles[part.from];
	}

	function spanCommand(track, part) {
		local from = track.tiles[part.from];
		local to = track.tiles[part.to];
		if (part.tunnel) return function():(from) { return AITunnel.BuildTunnel(AIVehicle.VT_RAIL, from); };
		local type = fastestBridge(AIMap.DistanceManhattan(from, to) + 1);
		return function():(type, from, to) { return AIBridge.BuildBridge(AIVehicle.VT_RAIL, type, from, to); };
	}

	function fastestBridge(length) {
		local list = AIBridgeList_Length(length);
		list.Valuate(AIBridge.GetMaxSpeed);
		list.Sort(AIList.SORT_BY_VALUE, false);
		return list.IsEmpty() ? -1 : list.Begin();
	}

	function buildSpan(track, part, notes) {
		local from = track.tiles[part.from];
		if (part.tunnel) notes.tunnel(from);
		else notes.bridge(from);
		return Act.build(spanCommand(track, part));
	}

	/*
	 * One-way path signals: one on the first piece, then every seventh piece,
	 * on every climbing piece, before and after each bridge or tunnel, and on
	 * the last piece before the yard. A tile that cannot take a signal (a
	 * crossing, a tile shared with the partner's junctions) passes its turn on.
	 */
	function signal(track, notes) {
		local tiles = track.tiles;
		local count = tiles.len();
		local since = 7;
		for (local index = 0; index < count; index++) {
			if (!track.isPlain(index)) {
				since = 7;
				continue;
			}
			local tile = tiles[index];
			local prev = track.before(index);
			local before_span = index + 1 < count && track.spanStarts(index + 1);
			if (since >= 7 || before_span || index == count - 1) {
				if (placeSignal(tile, prev, notes)) since = 0;
			} else if (climbs(track, index)) {
				if (placeSignal(tile, prev, notes)) since = 3;
			}
			since++;
		}
	}

	/* A straight piece on an incline that rises in the direction of travel. */
	function climbs(track, index) {
		if (!track.isStraight(index)) return false;
		local tile = track.tiles[index];
		local slope = AITile.GetSlope(tile);
		if (slope == AITile.SLOPE_FLAT) return false;
		return slope == TrackGeo.incline[Grid.headingTo(track.before(index), tile)];
	}

	function placeSignal(tile, front, notes) {
		if (AIRail.GetSignalType(tile, front) != AIRail.SIGNALTYPE_NONE) return true;
		local built = Act.build(function():(tile, front) {
			return AIRail.BuildSignal(tile, front, AIRail.SIGNALTYPE_PBS_ONEWAY);
		});
		if (built) notes.signal(tile, front);
		return built;
	}
}
