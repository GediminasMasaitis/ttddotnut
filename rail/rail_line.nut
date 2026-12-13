/*
 * ttddotnut - rail/rail_line.nut
 * RailLine: a railway between two yards with the trains that run on it.
 *
 * A line owns its track outright; nothing is shared with other lines except
 * that a feeder's unloading yard is part of the station it feeds. A single
 * track line has one train and no signals. A double track line has a one-way
 * track each way and gets more trains as cargo piles up at its source, up to
 * what the stations can turn round.
 */

class RailLine extends Line {
	static REDESIGN_DAYS = 730;    /* how often the train design is looked at again */

	src_yard = null;
	dst_yard = null;
	tracks = null;         /* one RailTrack (single) or two: out, back */
	depot = -1;            /* where trains are bought and serviced */
	single = false;
	rail_type = 0;
	path_tiles = 0;        /* track length plus one platform, for travel times */
	climb = 0;             /* steepest climb, in slope tiles under one train */
	extras = null;         /* [{ cargo, supply }] carried besides the main cargo */
	design_date = 0;
	results = null;        /* yearly profits, oldest first */
	reviewed_year = 0;
	pass = 0;              /* counts tend() calls */
	promise = 0;           /* yearly income a town line was planned with, until it has been checked against reality */
	sold_year = 0;         /* calendar year `sold_now` belongs to */
	sold_now = 0;          /* this year's profit of trains already sold */
	sold_before = 0;       /* last year's profit of trains sold since */
	crowded = 0;           /* passes in a row with every source platform taken */
	rest_until = 0;        /* no new trains before this date */
	strays = null;         /* trains that reported they cannot find their way: train -> { where, passes } */

	constructor() {
		::Line.constructor();
		mode = "rail";
		tracks = [];
		extras = [];
		results = [];
		strays = {};
	}

	function platformTiles() {
		return Util.lesser(src_yard.length, dst_yard.length);
	}

	/* ---- train design ---- */

	/* What a town handed over to our station there last month, before the station rating took its share. */
	function seenAt(key, station, c) {
		local place = Atlas.node(key);
		if (!place.alive()) return 0;
		local moved = AITown.GetLastMonthSupplied(place.id, c);
		local sharers = Lines.loadingAt(key, c).len();
		if (sharers > 1) moved /= sharers;
		local rating = AIStation.HasCargoRating(station, c) ? AIStation.GetCargoRating(station, c) : 67;
		return moved * 100 / Util.greater(rating, 35);
	}

	/*
	 * The monthly supply of a cargo as the line really sees it. An industry
	 * gives a station all it makes; of a town a station only gets the houses
	 * around it, so there the figure is taken from what was really collected.
	 */
	function seenSupply(c) {
		if (src_key == null || !Atlas.node(src_key).isTown()) return sourceSupply(c);
		local own = seenAt(src_key, src_station, c) + AIStation.GetCargoWaiting(src_station, c) / 8;
		foreach (feeder in Lines.feedersInto(src_station)) {
			if (feeder.carries(c)) own += feeder.delivered(c);
		}
		if (!two_way || dst_key == null || !Atlas.node(dst_key).isTown()) return own;
		local theirs = seenAt(dst_key, dst_station, c);
		return (2 * own + Util.lesser(own, theirs)) / 3;
	}

	/* The chain fields of the current quote, to carry over into a new one. */
	function chain() {
		local context = {};
		if (quote == null) return context;
		foreach (field in ["pay_distance", "transit_extra", "cascade", "onward_cost", "onward_fleet"]) {
			if (field in quote) context[field] <- quote[field];
		}
		return context;
	}

	function shape(measured) {
		local own = { platform_tiles = platformTiles(), path_tiles = path_tiles, free = true };
		if (measured) own.measured <- true;
		return own;
	}

	/*
	 * The best train for the line as it stands, for `supply` units a month of
	 * the main cargo. `measured` tells that the supply figures were observed.
	 */
	function designFor(supply, measured, keep_engine = -1) {
		local hints = shape(measured);
		hints.single <- single;
		hints.extras <- extras;
		hints.climb <- climb;
		hints.wide <- true;
		hints.own_trains <- AIVehicleList_Group(group).Count();
		if (keep_engine != -1) hints.keep <- keep_engine;
		local distance = AIMap.DistanceManhattan(src_yard.origin, dst_yard.origin);
		local design = TrainModel.best(cargo, distance, supply, two_way, hints, chain());
		if (design != null) design.shape <- shape(measured);
		return design;
	}

	/* The current train priced for the supply as it is now. */
	function currentWorth(supply) {
		local distance = AIMap.DistanceManhattan(src_yard.origin, dst_yard.origin);
		local q = Econ.blank("rail", cargo, distance, supply, two_way);
		foreach (field, value in chain()) q[field] <- value;
		local loads = [];
		foreach (part in quote.design.parts) {
			local amount = supply;
			foreach (extra in extras) {
				if (extra.cargo == part.cargo) amount = extra.supply;
			}
			loads.append([amount, part.cargo == cargo ? q.cascade : 0]);
		}
		local own = shape(true);
		own.own_trains <- AIVehicleList_Group(group).Count();
		if (TrainModel.price(q, quote.design, single, loads, own) == null) return null;
		q.shape <- shape(true);
		if (loads.len() > 1) q.loads <- loads;
		return q;
	}

	/* Take over a design: it is what new trains are built to from now on. */
	function adopt(design) {
		quote = design;
		fleet_cap = design.fleet_max;
		design_date = AIDate.GetCurrentDate();
		cargos = [cargo];
		foreach (part in design.design.parts) {
			if (part.cargo != cargo) cargos.append(part.cargo);
		}
		touch();
	}

	/* Is this train built to the current design? */
	function upToDate(train) {
		local consist = quote.design;
		if (AIVehicle.GetEngineType(train) != consist.engine) return false;
		local count = consist.locos;
		foreach (part in consist.parts) count += part.count;
		return AIVehicle.GetNumWagons(train) == count;
	}

	/*
	 * Now and then, and when the locomotive is no longer made: price the
	 * trains for the supply the line really has, and change the design when
	 * another one would do clearly better.
	 */
	function freshenDesign() {
		local today = AIDate.GetCurrentDate();
		local gone = !AIEngine.IsBuildable(quote.engine);
		if (!gone && today - design_date < Util.greater(REDESIGN_DAYS, 6 * quote.cruise_days)) return;
		design_date = today;
		local supply = Util.greater(30, seenSupply(cargo) * 5 / 4);
		foreach (extra in extras) extra.supply = seenSupply(extra.cargo) * 5 / 4;
		local now = gone ? null : currentWorth(supply);
		if (now != null) {
			/* Keep the books of the running design in step with the supply. */
			quote = now;
			fleet_cap = Util.greater(fleet_cap, now.fleet_max);
			touch();
		}
		if (!gone && !Bank.earns(20000)) return;
		local better = designFor(supply, true, gone ? -1 : quote.engine);
		if (better == null || better.design.sig == quote.design.sig) return;
		if (now != null) {
			/* New trains cost money and the old ones sell at a loss: the gain has to show clearly. */
			if (better.value * 100 < now.value * 115) return;
			if ((better.income - now.income) * 3 < better.price * Util.greater(1, fleetCount()) * 4 / 10) return;
		}
		Log.info("new train design for " + label() + ": " + RailLine.designText(better));
		adopt(better);
	}

	/* Old trains make room for the new design one at a time, once they have earned their price back. */
	function retireOldTrain() {
		if (!Bank.earns(20000)) return;
		foreach (train, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.IsStoppedInDepot(train) || upToDate(train)) continue;
			if (AIVehicle.GetAge(train) < 730 && AIEngine.IsBuildable(AIVehicle.GetEngineType(train))) continue;
			recall(train);
			return;
		}
	}

	static function designText(q) {
		local consist = q.design;
		local text = AIEngine.GetName(consist.engine) + (consist.locos > 1 ? " x" + consist.locos : "");
		foreach (part in consist.parts) text += " + " + part.count + " " + AIEngine.GetName(part.wagon);
		return text + ", " + (q.single ? "single track" : "x" + q.fleet + " of " + q.fleet_max)
			+ ", " + q.cruise_days + "+" + q.wait_days + " days, income " + q.income;
	}

	/* ---- building trains ---- */

	function sellAll(vehicles) {
		foreach (vehicle in vehicles) {
			if (AIVehicle.IsValidVehicle(vehicle)) AIVehicle.SellWagonChain(vehicle, 0);
		}
	}

	/*
	 * Buy a locomotive or a wagon in the depot. A wagon bought while `row`, a
	 * loose row of its own type, stands there couples to that row at once and
	 * has no number of its own afterwards: the row's number is handed back for it.
	 */
	function buyUnit(engine, load, row = -1) {
		local home = depot;
		local unit = Act.buy(function():(home, engine, load, row) {
			local units = row == -1 ? 0 : AIVehicle.GetNumWagons(row);
			local built = AIVehicle.BuildVehicleWithRefit(home, engine, load);
			if (row != -1 && !AIVehicle.IsValidVehicle(built) && AIVehicle.GetNumWagons(row) > units) return row;
			return built;
		}, AIEngine.GetPrice(engine) + Bank.priced(500));
		if (unit != -1) TrainModel.train_spend += AIEngine.GetPrice(engine);
		return unit;
	}

	/*
	 * Put a train of the current design together in the depot.
	 * Returns the train (stopped, without orders) or -1.
	 */
	function assemble() {
		local consist = quote.design;
		local limit = platformTiles() * 16;
		local train = -1;
		local loose = [];
		for (local i = 0; i < consist.locos; i++) {
			local unit = buyUnit(consist.engine, cargo);
			if (unit == -1) {
				sellAll(loose);
				return -1;
			}
			loose.append(unit);
			if (train == -1) {
				train = unit;
				Stock.learnLength(consist.engine, AIVehicle.GetLength(unit));
			} else if (!AIVehicle.MoveWagonChain(unit, 0, train, AIVehicle.GetNumWagons(train) - 1)) {
				sellAll(loose);
				return -1;
			}
		}
		foreach (part in consist.parts) {
			/*
			 * The wagons of a part couple to each other in the depot as they are
			 * bought, and the row joins the train with one command; moved over
			 * one by one, every wagon cost a turn more.
			 */
			local row = -1;
			local row_length = 0;
			local train_length = AIVehicle.GetLength(train);
			for (local i = 0; i < part.count; i++) {
				local wagon = buyUnit(part.wagon, part.cargo, row);
				if (wagon == -1) {
					sellAll(loose);
					return -1;
				}
				if (row == -1) {
					row = wagon;
					loose.append(wagon);
				} else if (wagon != row) {
					/* It stayed on its own: couple it by hand. */
					loose.append(wagon);
					if (!AIVehicle.MoveWagon(wagon, 0, row, AIVehicle.GetNumWagons(row) - 1)) {
						sellAll(loose);
						return -1;
					}
				}
				local now = AIVehicle.GetLength(row);
				local grew = Stock.learnLength(part.wagon, now - row_length);
				row_length = now;
				if (train_length + row_length > limit) {
					/* Longer than the figures said: the design has to be made again. */
					if (!grew) Stock.learnLength(part.wagon, Stock.length(part.wagon) + 1);
					sellAll(loose);
					return -1;
				}
			}
			if (row != -1 && !AIVehicle.MoveWagonChain(row, 0, train, AIVehicle.GetNumWagons(train) - 1)) {
				Stock.banPair(consist.engine, part.wagon);
				sellAll(loose);
				return -1;
			}
			Stock.learnCapacity(part.wagon, part.cargo, AIVehicle.GetCapacity(train, part.cargo) / Util.greater(1, part.count));
		}
		if (AIVehicle.GetCapacity(train, cargo) <= 0) {
			sellAll(loose);
			return -1;
		}
		return train;
	}

	/* The orders every train of the line shares. */
	function writeOrders(train) {
		local base = AIOrder.OF_NON_STOP_INTERMEDIATE;
		local load_at = src_yard.at(0, 0);
		local unload_at = dst_yard.at(0, 0);
		local unload;
		if (feeds != -1) unload = AIOrder.OF_TRANSFER | AIOrder.OF_NO_LOAD;
		else if (two_way) unload = AIOrder.OF_NONE;
		else unload = AIOrder.OF_UNLOAD | AIOrder.OF_NO_LOAD;
		if (!AIOrder.AppendOrder(train, load_at, base | AIOrder.OF_FULL_LOAD_ANY)) return false;
		if (Rules.breakdowns > 0 && depot != -1) AIOrder.AppendOrder(train, depot, base | AIOrder.OF_SERVICE_IF_NEEDED);
		return AIOrder.AppendOrder(train, unload_at, base | unload);
	}

	function orderMate(except) {
		foreach (other, _ in AIVehicleList_Group(group)) {
			if (other != except && AIOrder.GetOrderCount(other) >= 2) return other;
		}
		return -1;
	}

	/* Build one train of the current design from scratch and send it off. */
	function buildTrain() {
		if (quote == null || depot == -1 || slotsLeft() <= 0) return -1;
		local exec = AIExecMode();
		AIRail.SetCurrentRailType(rail_type);
		local was_building = building;
		building = true;
		local train = assemble();
		if (train == -1 && Act.last_error != AIError.ERR_NOT_ENOUGH_CASH && Act.last_error != AIVehicle.ERR_VEHICLE_TOO_MANY) {
			/* What was learnt on the way (lengths, pairs that do not couple) may call for another design. */
			local again = designFor(quote.supply, "measured" in quote.shape);
			if (again != null) {
				adopt(again);
				train = assemble();
			}
		}
		building = was_building;
		if (train == -1) return -1;
		AIGroup.MoveVehicle(group, train);
		local mate = orderMate(train);
		local ordered = (mate != -1 && AIOrder.ShareOrders(train, mate)) || writeOrders(train);
		if (!ordered || !AIVehicle.StartStopVehicle(train)) {
			Log.warn("train of " + label() + " cannot start: " + AIError.GetLastErrorString());
			AIVehicle.SellWagonChain(train, 0);
			return -1;
		}
		return train;
	}

	function cloneTrain(model) {
		if (slotsLeft() <= 2) return -1;
		local exec = AIExecMode();
		local home = depot;
		local train = Act.buy(function():(home, model) {
			return AIVehicle.CloneVehicle(home, model, true);
		}, quote.price + Bank.priced(1000));
		if (train == -1) return -1;
		TrainModel.train_spend += quote.price;
		if (AIOrder.GetOrderCount(train) < 2 || !AIVehicle.StartStopVehicle(train)) {
			AIVehicle.SellWagonChain(train, 0);
			return -1;
		}
		return train;
	}

	/* One more train: a copy of a running one when that is of the current design. */
	function addTrain() {
		local model = -1;
		foreach (train, _ in AIVehicleList_Group(group)) {
			if (!AIVehicle.IsStoppedInDepot(train) && upToDate(train)) {
				model = train;
				break;
			}
		}
		if (model != -1) {
			local copy = cloneTrain(model);
			if (copy != -1) return copy;
		}
		return buildTrain();
	}

	/* ---- looking after the line ---- */

	/* Sell the trains parked in a depot, keeping what they earned in the books of the line. */
	function sellParked() {
		local year = AIDate.GetYear(AIDate.GetCurrentDate());
		if (year != sold_year) {
			sold_before = year == sold_year + 1 ? sold_now : 0;
			sold_now = 0;
			sold_year = year;
		}
		foreach (train, _ in AIVehicleList_Group(group)) {
			if (!AIVehicle.IsStoppedInDepot(train)) continue;
			local this_year = AIVehicle.GetProfitThisYear(train);
			local last_year = AIVehicle.GetProfitLastYear(train);
			if (!AIVehicle.SellWagonChain(train, 0)) continue;
			sold_now += this_year;
			sold_before += last_year;
		}
	}

	function profitLastYear() {
		return AIGroup.GetProfitLastYear(group) + sold_before;
	}

	function profitThisYear() {
		return AIGroup.GetProfitThisYear(group) + sold_now;
	}

	/* Trains standing at the platforms of the source. */
	function trainsLoading() {
		local count = 0;
		foreach (train, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.GetState(train) != AIVehicle.VS_AT_STATION) continue;
			if (AIStation.GetStationID(AIVehicle.GetLocation(train)) == src_station) count++;
		}
		return count;
	}

	/*
	 * Is enough waiting at the source to justify another train? With no
	 * train at the platform a full load must be there already, or half of one
	 * while the rating shows that cargo is being lost.
	 */
	function cargoCallsForTrain(model) {
		foreach (c in cargos) {
			local room = AIVehicle.GetCapacity(model, c);
			if (room <= 0) continue;
			local waiting = AIStation.GetCargoWaiting(src_station, c);
			if (waiting >= room) return true;
			if (waiting > room / 2 && AIStation.HasCargoRating(src_station, c) && AIStation.GetCargoRating(src_station, c) < 50) return true;
		}
		return false;
	}

	/* The loading train with the least on board goes when the platforms are jammed. */
	function thinOut() {
		local victim = -1;
		local least = -1;
		foreach (train, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.GetState(train) != AIVehicle.VS_AT_STATION) continue;
			if (AIStation.GetStationID(AIVehicle.GetLocation(train)) != src_station) continue;
			local load = AIVehicle.GetCargoLoad(train, cargo);
			if (least == -1 || load < least) {
				least = load;
				victim = train;
			}
		}
		if (victim == -1) return;
		Log.info("too many trains wait at the source of " + label() + ": one is withdrawn");
		recall(victim);
		fleet_cap = Util.greater(1, fleetCount() - 1);
		rest_until = AIDate.GetCurrentDate() + 180;
	}

	function grow() {
		local running = fleetCount();
		if (running == 0) {
			if (AIDate.GetCurrentDate() < rest_until) return;
			if (isFeeder() && !wantsMore(cargo)) return;
			if (buildTrain() == -1) rest_until = AIDate.GetCurrentDate() + 30;
			return;
		}
		if (single) return;
		local loading = trainsLoading();
		if (loading >= src_yard.platforms) {
			if (++crowded >= 4 && running > 1) {
				crowded = 0;
				thinOut();
			}
			return;
		}
		crowded = 0;
		/* A train at the platform takes what arrives; more are needed only when cargo is left over. */
		if (loading > 0 || running >= fleet_cap || AIDate.GetCurrentDate() < rest_until) return;
		local model = -1;
		foreach (train, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.IsStoppedInDepot(train)) continue;
			if (AIVehicle.IsInDepot(train)) return;
			model = train;
		}
		if (model == -1 || !cargoCallsForTrain(model)) return;
		if (isFeeder() && !wantsMore(cargo)) return;

		local short = quote.fleet - running;
		local count = short >= 15 ? 6 : (short >= 9 ? 4 : (short >= 1 ? 2 : 1));
		local room = Util.greater(1, AIVehicle.GetCapacity(model, cargo));
		count = Util.lesser(count, fleet_cap - running);
		count = Util.clamp(AIStation.GetCargoWaiting(src_station, cargo) / room, 1, count);
		for (local i = 0; i < count; i++) {
			if (Bank.reach() < quote.price + Bank.priced(5000)) break;
			if (addTrain() == -1) break;
		}
	}

	/*
	 * The one train of a single-track line is all it will ever carry. Once
	 * money is no longer what holds the company back, such a line counts as
	 * full: that lets the planner put a bigger line at the same source, and
	 * this one makes way when it comes (see outclassed()).
	 */
	function saturated(c) {
		if (single && !two_way && !isFeeder() && src_key != null && Econ.goal == Econ.GOAL_PACE
				&& AIDate.GetCurrentDate() - born > 700) return true;
		return ::Line.saturated(c);
	}

	/* Does the destination still take what the trains bring? */
	function destinationTakes() {
		if (feeds != -1) {
			local next = fedLine();
			return next != null && next.active();
		}
		local accepted = AICargoList_StationAccepting(dst_station);
		foreach (c in cargos) {
			if (accepted.HasItem(c)) return true;
		}
		return Lines.loadingAtStation(dst_station, cargo).len() > (two_way ? 1 : 0);
	}

	function checkHealth() {
		if (!AIRail.IsRailStationTile(src_yard.at(0, 0)) || !AIRail.IsRailStationTile(dst_yard.at(0, 0))
				|| !AIStation.IsValidStation(src_station) || !AIStation.IsValidStation(dst_station)) {
			retire("(station gone)");
			return;
		}
		if (feeds != -1 && fedLine() == null) {
			retire("(nothing to feed)");
			return;
		}
		local takes = destinationTakes();
		if (state == Line.OPEN && !takes) {
			/* Towns come and go as acceptors; keep delivering there. */
			if (dst_key != null && Atlas.node(dst_key).isTown()) return;
			pause();
		} else if (state == Line.PAUSED && takes) {
			reopen();
		}
	}

	/* A lone train on single track makes way once a double line serves the same source and wants the cargo. */
	function outclassed() {
		if (!single || isFeeder() || src_key == null) return false;
		foreach (other in Lines.loadingAt(src_key, cargo)) {
			if (other == this || other.mode != "rail" || !other.active()) continue;
			if (!other.single && other.wantsMore(cargo)) return true;
		}
		return false;
	}

	function tend() {
		if (building) return;
		pass++;
		if (state == Line.ENDING) {
			finishRetiring();
			return;
		}
		if (state == Line.GONE) return;
		sellParked();
		checkHealth();
		if (state != Line.OPEN) {
			if (state == Line.PAUSED) recallAll();
			return;
		}
		if (pass % 8 == 0 && outclassed()) {
			retire("(a double line took over)");
			return;
		}
		if (strays.len() > 0) {
			watchStrays();
			if (state != Line.OPEN) return;
		}
		AIRail.SetCurrentRailType(rail_type);
		freshenDesign();
		if (pass % 4 == 0) retireOldTrain();
		grow();
	}

	/* A feeder was added or the line we feed changed: the supply figures are stale. */
	function networkChanged() {
		touch();
		design_date = Util.lesser(design_date, AIDate.GetCurrentDate() - REDESIGN_DAYS + 120);
	}

	/*
	 * The game says a train cannot find its way. That also happens for a
	 * moment when a train leaves a depot the wrong way round, so the train is
	 * only watched from here on.
	 */
	function vehicleLost(vehicle) {
		if (vehicle in strays) return;
		strays[vehicle] <- { where = AIVehicle.GetLocation(vehicle), passes = 0 };
		Log.debug("a train of " + label() + " lost its way at " + Grid.text(AIVehicle.GetLocation(vehicle)));
	}

	/* A watched train that keeps wandering about one spot for a month is stuck for good: the line has a flaw. */
	function watchStrays() {
		foreach (train in Util.keysOf(strays)) {
			local mark = strays[train];
			if (!AIVehicle.IsValidVehicle(train) || AIVehicle.GetGroupID(train) != group) {
				delete strays[train];
				continue;
			}
			local doing = AIVehicle.GetState(train);
			local here = AIVehicle.GetLocation(train);
			local moving = doing == AIVehicle.VS_RUNNING || doing == AIVehicle.VS_BROKEN;
			if (!moving || AIMap.DistanceManhattan(here, mark.where) > 10) {
				delete strays[train];
				continue;
			}
			if (++mark.passes < 5) continue;
			Log.warn("a train of " + label() + " is stuck at " + Grid.text(here));
			retire("(trains cannot find their way)");
			return;
		}
	}

	/* Once a year, in the last quarter: note the result and give up on a line that keeps losing money. */
	function yearEnd() {
		local today = AIDate.GetCurrentDate();
		local year = AIDate.GetYear(today);
		if (AIDate.GetMonth(today) < 10 || reviewed_year == year || state != Line.OPEN) return;
		reviewed_year = year;
		if (today - born < 300) return;
		local earned = profitLastYear();
		results.append(earned);
		if (results.len() > 5) results.remove(0);
		Log.info(label() + " made " + Log.money(earned) + " last year and " + Log.money(profitThisYear())
			+ " so far this year with " + fleetCount() + " trains; the design promised " + Log.money(quote.income));
		/* A town line that has run since before this year began shows how much of a town a station collects. */
		if (promise > 0 && born < AIDate.GetDate(year, 1, 1) - 60) {
			local days = today - AIDate.GetDate(year, 1, 1);
			TrainModel.learnTownShare(profitThisYear() * 365 / days, promise);
			promise = 0;
		}
		if (isFeeder() || results.len() < 2) return;
		if (results[results.len() - 1] + results[results.len() - 2] + profitThisYear() < 0) retire("(it loses money)");
	}

	/* Remove everything the line built. */
	function tearDown() {
		local exec = AIExecMode();
		foreach (track in tracks) track.remove();
		tracks = [];
		if (dst_yard != null) dst_yard.remove();
		if (src_yard != null) src_yard.remove();
		if (Stock.depot == depot) Stock.depot = -1;
		depot = -1;
	}

	function pack() {
		local data = packBase();
		data.src_yard <- src_yard.pack();
		data.dst_yard <- dst_yard.pack();
		data.tracks <- [];
		foreach (track in tracks) data.tracks.append(track.pack());
		data.depot <- depot;
		data.single <- single;
		data.rail_type <- rail_type;
		data.path_tiles <- path_tiles;
		data.climb <- climb;
		data.extras <- extras;
		data.design_date <- design_date;
		data.results <- results;
		data.reviewed_year <- reviewed_year;
		data.rest_until <- rest_until;
		data.sold_year <- sold_year;
		data.sold_now <- sold_now;
		data.sold_before <- sold_before;
		data.promise <- promise;
		return data;
	}

	static function unpack(data) {
		local line = RailLine();
		line.unpackBase(data);
		line.src_yard = Yard.unpack(data.src_yard);
		line.dst_yard = Yard.unpack(data.dst_yard);
		foreach (record in data.tracks) line.tracks.append(RailTrack.unpack(record));
		line.depot = data.depot;
		line.single = data.single;
		line.rail_type = data.rail_type;
		line.path_tiles = data.path_tiles;
		line.climb = data.climb;
		line.extras = data.extras;
		line.design_date = data.design_date;
		line.results = data.results;
		line.reviewed_year = data.reviewed_year;
		line.rest_until = data.rest_until;
		line.sold_year = data.sold_year;
		line.sold_now = data.sold_now;
		line.sold_before = data.sold_before;
		line.promise = data.promise;
		return line;
	}
}
