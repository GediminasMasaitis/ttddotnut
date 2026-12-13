/*
 * ttddotnut - rail/rail_build.nut
 * RailBuild: turns a plan into a railway - design a train, find two yard
 * sites, build the yards, have the track laid between them, design the train
 * again for the track as it really is, and send the first trains off.
 * Where a double line was wanted but has no room - no yard sites with open
 * ground in front, or no way for the second track - a single track with one
 * train is built instead. Whatever goes wrong, everything built so far comes
 * off the map again.
 */

RailBuild <- {
	/* Single-track lines of ours at the source of a plan: a bigger line built there takes over from them. */
	function replacedBy(plan) {
		local list = [];
		if (plan.kind != "line" || plan.two_way) return list;
		foreach (line in Lines.loadingAt(plan.src.key, plan.cargo)) {
			if (line.mode == "rail" && line.active() && line.single && !line.isFeeder()) list.append(line);
		}
		return list;
	}

	/* The monthly supply to design for: what the place should give once it is served well. */
	function supplyOf(plan, replaced) {
		local own = plan.src.prospect(plan.cargo, "rail");
		if (replaced.len() > 0) {
			/* The place shares its output evenly among the lines loading there; the replaced ones hand theirs over. */
			local sharers = Lines.loadingAt(plan.src.key, plan.cargo).len() + 1;
			own = own * sharers / Util.greater(1, sharers - replaced.len());
		}
		if (plan.two_way) {
			local theirs = plan.dst.prospect(plan.cargo, "rail");
			own = (2 * own + Util.lesser(own, theirs)) / 3;
		}
		if (plan.kind == "feeder") own = Util.lesser(own, Util.greater(plan.supply, 50) * 3 / 2);
		return Util.greater(50, own);
	}

	/* A line that takes over from others must earn clearly more than they do, or it is not worth its track. */
	function worthReplacing(design, replaced) {
		local earned = 0;
		foreach (line in replaced) earned += Util.greater(line.profitLastYear(), line.profitThisYear());
		local outlay = Util.greater(1, design.price * design.fleet + design.build_cost);
		return (design.income - earned) * 1000 / outlay >= 300;
	}

	function extrasOf(plan) {
		local list = [];
		foreach (extra in plan.extras) list.append({ cargo = extra.cargo, supply = extra.supply * 3 / 2 });
		return list;
	}

	/* The chain fields the planner worked out for this flow. */
	function contextOf(plan) {
		local context = {};
		foreach (field in ["pay_distance", "transit_extra", "cascade", "onward_cost", "onward_fleet"]) {
			if (field in plan.quote) context[field] <- plan.quote[field];
		}
		return context;
	}

	/* Single or double track: null leaves it to the figures. */
	function trackChoice(plan) {
		if (plan.src.isProcessor()) return false;
		return null;
	}

	/* The best train for the same job on a single track, when that is worth having at all; else null. */
	function singleInstead(plan, distance, supply, hints, context) {
		hints.single <- true;
		local lone = TrainModel.best(plan.cargo, distance, supply, plan.two_way, hints, context);
		return (lone != null && lone.value > 0) ? lone : null;
	}

	function platformWish(design, distance) {
		local limit = Util.lesser(Rules.max_train_tiles, Rules.station_spread);
		local wish = Util.greater(design.design.tiles, 4 + distance / 68);
		return Util.clamp(wish, 3, limit);
	}

	function wantDestination(plan, design, length, src_tile) {
		local feeder = plan.kind == "feeder";
		return {
			node = plan.dst, join = feeder ? plan.station : -1, cargo = plan.cargo,
			loads = plan.two_way, unloads = !feeder, toward = src_tile,
			platforms = design.single ? 1 : 2, length = length, depot = false
		};
	}

	function wantSource(plan, design, dst_yard) {
		return {
			node = plan.src, join = -1, cargo = plan.cargo,
			loads = true, unloads = plan.two_way, toward = dst_yard.at(0, dst_yard.length),
			platforms = design.single ? 1 : (design.fleet >= 3 ? 3 : 2), length = dst_yard.length, depot = true
		};
	}

	/*
	 * Pick both sites before anything is built: the destination first, then
	 * the source with the destination's ground kept free, so that no station
	 * goes up when its partner has nowhere to go. Then build them, falling back
	 * to the next best site when one cannot be built on after all.
	 * Returns [source yard, destination yard] or null with plan.failure set.
	 */
	function buildYards(plan, design, src_tile, dst_tile, journal) {
		local length = platformWish(design, AIMap.DistanceManhattan(src_tile, dst_tile));
		local least = Util.clamp(design.design.tiles * 2 / 3, 2, length);
		local dst_want = wantDestination(plan, design, length, src_tile);
		local dst_site = Yards.findShrinking(dst_want, least);
		if (dst_site == null) {
			plan.failure = "site_dst";
			return null;
		}
		local claimed = dst_site.claim();
		Land.hold(claimed);
		local src_want = wantSource(plan, design, dst_site);
		local src_site = Yards.findShrinking(src_want, least);
		if (src_site == null && src_want.platforms == 3) {
			src_want.platforms = 2;
			src_site = Yards.findShrinking(src_want, least);
		}
		Land.release(claimed);
		if (src_site == null) {
			plan.failure = "site_src";
			return null;
		}

		dst_want.length = dst_site.length;
		local dst_yard = Yards.establish(dst_want, dst_site.length, dst_site, journal);
		if (dst_yard == null) {
			plan.failure = "site_dst";
			return null;
		}
		/* The source gets the platform length of the destination that really went up. */
		if (src_site.length != dst_yard.length) src_site = null;
		src_want.length = dst_yard.length;
		src_want.toward = dst_yard.at(0, dst_yard.length);
		local src_yard = Yards.establish(src_want, Util.lesser(least, dst_yard.length), src_site, journal);
		if (src_yard == null) {
			plan.failure = "site_src";
			dst_yard.remove();
			return null;
		}
		return [src_yard, dst_yard];
	}

	/* Lay the track between two built yards. Returns the tracks (one or two) or null. */
	function layTrack(plan, src_yard, dst_yard, design, journal) {
		/*
		 * A search that fails costs its whole budget in time. Easy links are
		 * found within a few hundred steps and hard ones, where the search turns
		 * greedy, within a few thousand; what takes longer is nearly always shut
		 * off by something. So the budget is kept moderate; only the very first
		 * lines, when there is no income to lose by waiting, get a longer look.
		 */
		local options = {
			effort = Bank.earns(10000) ? 0.5 : 1,
			journal = journal,
			weak_engine = !TrainModel.climbs(design.design, 2),
			abort = function():(plan) {
				return !plan.src.alive() || (plan.dst != null && !plan.dst.alive());
			}
		};
		if (design.single) {
			local track = RailWorks.single(src_yard.ports().departs, dst_yard.ports().arrives, options);
			return track == null ? null : [track];
		}
		local pair = RailWorks.twin(src_yard.ports(), dst_yard.ports(), options);
		return pair == null ? null : [pair.out, pair.back];
	}

	/* Did the failed search stop far out, at something that lies across the way, rather than close to a yard? */
	function walled(distance) {
		return RailWorks.last_stats.shortfall > Util.greater(15, distance / 4);
	}

	function failureOfTrack(plan, src_yard, dst_yard) {
		local reason = RailWorks.last_failure;
		local stats = RailWorks.last_stats;
		Log.info("no track (" + reason + ") after " + stats.expansions + " search steps");
		if (reason == "money") {
			plan.failure = "money";
		} else if (reason == "abort") {
			plan.failure = "other";
		} else {
			/* A yard that turned out to be shut in speaks against its place, not against the pair. */
			plan.failure = stats.dead_end == "start" ? "site_src" : (stats.dead_end == "goal" ? "site_dst" : "path");
			Yards.spoil(src_yard, 1500);
			Yards.spoil(dst_yard, 1500);
		}
	}

	/* Take a half-built line off the map. */
	function undo(journal, yards) {
		foreach (yard in yards) yard.remove();
		Act.abort(journal);
	}

	function widenTowns(plan, line) {
		if (!Rail.has("TownReach")) return;
		if (plan.src.isTown()) TownReach.widen(line.src_station, plan.src.id);
		if (plan.dst != null && plan.dst.isTown()) TownReach.widen(line.dst_station, plan.dst.id);
	}

	function build(plan) {
		local feeder = plan.kind == "feeder";
		local src_tile = plan.src.tile();
		local dst_tile = feeder ? AIBaseStation.GetLocation(plan.station) : plan.dst.tile();
		local distance = AIMap.DistanceManhattan(src_tile, dst_tile);
		local replaced = replacedBy(plan);
		local supply = supplyOf(plan, replaced);
		local extras = extrasOf(plan);
		local context = contextOf(plan);
		local hints = { extras = extras, wide = true };
		local choice = trackChoice(plan);
		if (replaced.len() > 0) choice = false;
		if (choice != null) hints.single <- choice;

		local design = TrainModel.best(plan.cargo, distance, supply, plan.two_way, hints, context);
		if (design == null) {
			plan.failure = "money";
			return null;
		}
		Log.info("design: " + RailLine.designText(design));
		if (replaced.len() > 0 && !worthReplacing(design, replaced)) {
			Log.info("not enough better than the line it would replace");
			plan.failure = "other";
			return null;
		}
		local rail_type = design.design.rail_type;
		AIRail.SetCurrentRailType(rail_type);

		local spent = AIAccounting();
		local trains_before = TrainModel.train_spend;
		local journal = Act.begin();
		local sites = buildYards(plan, design, src_tile, dst_tile, journal);
		if (sites == null && !design.single) {
			/* Nowhere to put yards with room for two tracks in front: yards for one track fit in more places. */
			local lone = singleInstead(plan, distance, supply, hints, context);
			if (lone != null) {
				Log.info("no sites for a double line: a single one instead");
				design = lone;
				plan.failure = null;
				sites = buildYards(plan, design, src_tile, dst_tile, journal);
			}
		}
		if (sites == null) {
			Act.abort(journal);
			return null;
		}
		local src_yard = sites[0];
		local dst_yard = sites[1];
		Log.info("yards built at " + Grid.text(src_yard.origin) + " and " + Grid.text(dst_yard.origin)
			+ ", " + src_yard.platforms + "/" + dst_yard.platforms + " platforms of " + src_yard.length);

		AIRail.SetCurrentRailType(rail_type);
		local tracks = layTrack(plan, src_yard, dst_yard, design, journal);
		if (tracks == null && !design.single && RailWorks.last_failure == "path" && !walled(distance)) {
			/* No room for two tracks: one track and one train are better than no line. */
			local lone = singleInstead(plan, distance, supply, hints, context);
			if (lone != null) {
				Log.info("no double track after " + RailWorks.last_stats.expansions + " search steps: a single one instead");
				design = lone;
				AIRail.SetCurrentRailType(rail_type);
				tracks = layTrack(plan, src_yard, dst_yard, design, journal);
			}
		}
		if (tracks == null) {
			if (RailWorks.last_failure == "path" && walled(distance)) Rail.noteWall(src_tile, dst_tile);
			failureOfTrack(plan, src_yard, dst_yard);
			undo(journal, [src_yard, dst_yard]);
			return null;
		}
		AIRail.SetCurrentRailType(rail_type);
		local depot = src_yard.depot;
		if (depot == -1) depot = tracks[0].buildDepot(true, 4, journal);
		if (depot == -1) depot = tracks[tracks.len() - 1].buildDepot(false, 4, journal);
		if (depot == -1) {
			Log.info("no room for a depot beside the track");
			plan.failure = "other";
			undo(journal, [src_yard, dst_yard]);
			return null;
		}

		local line = RailLine();
		line.cargo = plan.cargo;
		line.cargos = [plan.cargo];
		line.two_way = plan.two_way;
		line.src_key = plan.src.key;
		line.dst_key = feeder ? null : plan.dst.key;
		line.feeds = feeder ? plan.into : -1;
		line.src_station = src_yard.station;
		line.dst_station = dst_yard.station;
		line.src_yard = src_yard;
		line.dst_yard = dst_yard;
		line.tracks = tracks;
		line.depot = depot;
		line.single = design.single;
		line.rail_type = rail_type;
		line.extras = extras;
		line.quote = design;
		line.path_tiles = tracks[0].length() + line.platformTiles();
		local tiles = line.platformTiles();
		foreach (track in tracks) line.climb = Util.greater(line.climb, track.steepest(tiles));
		Stock.depot = depot;

		/* Now that the track is there the train is designed for its real length and climbs. */
		local fitted = line.designFor(supply, false);
		if (fitted == null) {
			plan.failure = "other";
			undo(journal, [src_yard, dst_yard]);
			return null;
		}
		line.adopt(fitted);
		if (Cargos.isTownMade(plan.cargo) && plan.two_way) line.promise = fitted.income;
		Lines.enroll(line);
		Log.info("track of " + line.path_tiles + " tiles after " + RailWorks.last_stats.expansions + " search steps, climb " + line.climb + ": " + RailLine.designText(fitted));

		if (line.buildTrain() == -1) {
			Log.warn("no train could be bought: " + Act.errorText());
			plan.failure = Act.last_error == AIError.ERR_NOT_ENOUGH_CASH ? "money" : "other";
			Lines.forget(line);
			if (AIGroup.IsValidGroup(line.group)) AIGroup.DeleteGroup(line.group);
			undo(journal, [src_yard, dst_yard]);
			return null;
		}
		Act.commit(journal);
		TrainModel.learnCost(design, spent.GetCosts() - (TrainModel.train_spend - trains_before));
		widenTowns(plan, line);
		return line;
	}
}
