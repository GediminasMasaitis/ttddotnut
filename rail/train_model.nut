/*
 * ttddotnut - rail/train_model.nut
 * What a train can do and what a rail line built around it would earn.
 *
 * A "consist" is a plain table (no floats, so it can sit inside a saved
 * quote) describing one train: locomotive type and count, wagons per cargo,
 * and the figures derived from them: length, loaded weight, cruise speed, how
 * long it takes to get going. Consists are cached by their make-up.
 *
 * TrainModel.best() searches locomotive types, locomotive counts, a handful
 * of wagon counts and single against double track, and returns the quote with
 * the highest figure of merit. The cargo a line is credited with never
 * exceeds what the source hands over: with more trains than the supply fills,
 * each one simply waits longer for its load.
 *
 * Three figures are learnt from experience and kept in the savegame: what
 * track really costs against the textbook formula, how much of a town one
 * station collects, and the money spent on trains.
 */

TrainModel <- {
	LOCO_TYPES = 3,        /* locomotive types looked at per quote */
	MIN_ROI = 200,         /* yearly income per 1000 invested below which a line is not worth having */
	consists = null,       /* make-up signature -> consist */
	stock_version = 0,     /* Stock.version the cached consists were made with */
	cost_scale = 100,      /* measured construction cost against the formula, percent */
	train_spend = 0,       /* money put into trains so far; lets a builder tell track costs from train costs */
	town_share = 0,        /* percent of a town's passengers and mail one rail station really gets */

	function setup() {
		consists = {};
		/* A station of its own sees only the houses around it; pieces spread over the town see most. */
		if (town_share == 0) town_share = (Rail.has("TownReach") && Rules.distant_join) ? 85 : 40;
	}

	/* A town line reports what a full year really earned against what its design promised. */
	function learnTownShare(earned, promised) {
		if (promised <= 0) return;
		local seen = Util.clamp(town_share * Util.greater(0, earned) / promised, 20, 100);
		town_share = (3 * town_share + seen) / 4;
		Log.info("town lines are now taken to collect " + town_share + "% of what a town makes");
	}

	/* A finished line tells what it really cost; later quotes lean towards that. */
	function learnCost(q, cost) {
		local planned = Util.greater(1, q.track_cost * 100 / cost_scale);
		cost_scale = (3 * cost_scale + Util.clamp(cost * 100 / planned, 40, 160)) / 4;
		Log.info("the line cost " + cost + " to build (" + planned + " by the book); rail costs are now put at " + cost_scale + "%");
	}

	/* ---- train physics (the game's realistic acceleration model) ---- */

	/* Air drag coefficient of a train of `count` vehicles whose top speed is `top`. */
	function airDrag(top, count) {
		local base = top <= 10 ? 192 : Util.greater(1, 2048 / top);
		return 14 * (base + 3 * base * count / 20) / 1000.0;
	}

	/* Force in newtons the locomotives deliver at `speed` km/h. */
	function pullAt(consist, speed) {
		if (speed < 1) speed = 1;
		local by_power = consist.power * 2685.6 / speed;
		return by_power < consist.pull ? by_power : consist.pull.tofloat();
	}

	/* Force in newtons holding the train back at `speed`, with `on_slope` tons on a gradient. */
	function dragAt(consist, speed, on_slope) {
		local rolling = consist.weight * (25.0 + 15.0 * speed / 512);
		return rolling + on_slope * Rules.train_slope * 100.0 + consist.air1000 / 1000.0 * speed * speed;
	}

	/* The game's acceleration figure at a speed; 1 unit is about 0.58 km/h per day. */
	function surge(consist, speed, on_slope) {
		return (pullAt(consist, speed) - dragAt(consist, speed, on_slope)) / (4.0 * consist.weight);
	}

	/*
	 * Speed at which engine power and resistance balance, not capped by the
	 * top speed: what is left above the top speed tells how quickly the train
	 * regains it after a climb.
	 */
	function balanceSpeed(consist, on_slope) {
		local a = consist.air1000 / 1000.0;
		local b = consist.weight * 15.0 / 512;
		local c = consist.weight * 25.0 + on_slope * Rules.train_slope * 100.0;
		local power = consist.power * 2685.6;
		local v = power / c;
		for (local i = 0; i < 6; i++) {
			local f = ((a * v + b) * v + c) * v - power;
			local slope = (3 * a * v + 2 * b) * v + c;
			v -= f / slope;
		}
		return v;
	}

	/* Tons standing on a climb that is `slope_tiles` long: the locomotives first, then the densest wagons. */
	function slopeLoad(consist, slope_tiles) {
		local window = 16 * slope_tiles;
		if (window >= consist.units) return consist.weight;
		local loco = Stock.fact(consist.engine);
		local loco_units = Stock.length(consist.engine);
		local load = 0;
		for (local i = 0; i < consist.locos && window >= loco_units; i++) {
			load += loco.weight;
			window -= loco_units;
		}
		load += window * consist.dense100 / 100;
		return load < consist.weight ? load : consist.weight;
	}

	/* Can the train keep moving on a climb of `slope_tiles`? */
	function climbs(consist, slope_tiles) {
		if (slope_tiles <= 0) return true;
		local crawl = Util.clamp(consist.top / 4, 10, 30);
		return surge(consist, crawl, slopeLoad(consist, slope_tiles)) > 0.5;
	}

	/* ---- consists ---- */

	/*
	 * Build (or fetch) the consist of `locos` locomotives of type `loco` and
	 * the wagons in `parts`, an array of [wagon engine, cargo, count].
	 */
	function compose(loco, locos, parts) {
		if (stock_version != Stock.version) {
			consists = {};
			stock_version = Stock.version;
		}
		local sig = loco + "x" + locos;
		foreach (part in parts) sig += "|" + part[0] + ":" + part[1] + ":" + part[2];
		if (sig in consists) return consists[sig];

		local engine = Stock.fact(loco);
		local rail_type = Stock.railFor(loco);
		local main_cargo = parts.len() > 0 ? parts[0][1] : engine.cargo;
		local hold = engine.capacity > 0 ? Stock.capacity(loco, main_cargo) : 0;
		local units = locos * Stock.length(loco);
		local weight = locos * engine.weight;
		local price = locos * engine.price;
		local running = locos * engine.running;
		local top = Util.lesser(engine.speed, Stock.railSpeed(rail_type));
		local count = locos;
		local dense = 0;
		local total = hold * locos;
		local rows = [];
		foreach (part in parts) {
			local wagon = Stock.fact(part[0]);
			local each = Stock.capacity(part[0], part[1]);
			local laden = wagon.weight + cargoWeight(part[1], each);
			units += part[2] * Stock.length(part[0]);
			weight += part[2] * laden;
			price += part[2] * wagon.price;
			running += part[2] * wagon.running;
			count += part[2];
			total += part[2] * each;
			if (wagon.speed > 0 && wagon.speed < top) top = wagon.speed;
			local density = laden * 100 / Stock.length(part[0]);
			if (density > dense) dense = density;
			rows.append({ wagon = part[0], cargo = part[1], count = part[2], capacity = part[2] * each });
		}
		if (hold > 0) weight += locos * cargoWeight(main_cargo, hold);
		/* Locomotives wear out and are replaced when breakdowns are on; spread that over their life. */
		if (Rules.breakdowns > 0 && engine.life >= 365) running += engine.price * locos / (engine.life / 365);

		local trust = Rules.breakdowns == 0 ? 100 : engine.reliability / Rules.breakdowns;
		local consist = {
			sig = sig, engine = loco, locos = locos, parts = rows, rail_type = rail_type,
			units = units, tiles = (units + 15) / 16, weight = Util.greater(1, weight),
			power = locos * engine.power, pull = locos * engine.pull * 1000,
			top = top, price = price, running = running,
			capacity = (rows.len() > 0 ? rows[0].capacity : 0) + hold * locos, total_capacity = total,
			air1000 = (airDrag(engine.speed, count) * 1000).tointeger(), dense100 = dense,
			wear = 15000 / (trust + 50), ok = false, brisk = false,
			cruise = 0, start_days10 = 0, start_tiles10 = 0
		};
		pace(consist);
		consists[sig] <- consist;
		return consist;
	}

	function cargoWeight(cargo, amount) {
		local tons = AICargo.GetWeight(cargo, amount);
		return Cargos.isFreight(cargo) ? tons * Rules.freight_weight : tons;
	}

	/* Work out cruise speed and the cost of every start from the forces. */
	function pace(consist) {
		local hill = slopeLoad(consist, 1);
		local level_speed = balanceSpeed(consist, 0);
		local hill_speed = balanceSpeed(consist, hill);
		local mixed = (3 * level_speed + hill_speed) / 4;
		if (mixed > consist.top) mixed = consist.top.tofloat();
		consist.brisk = mixed >= consist.top * 0.9;
		/* Curves cost a third of whatever is above 111 km/h; breakdowns pull the average towards 60. */
		local cruise = ((mixed < 111 ? mixed : 111.0) + 2 * mixed) / 3;
		if (Rules.breakdowns > 0) cruise = (60 + 3 * cruise) / 4;
		if (cruise < 1) return;
		local push = surge(consist, cruise / 2, 0);
		if (push <= 1) return;
		local start_days = cruise / (push * 0.578);
		consist.cruise = cruise.tointeger();
		consist.start_days10 = (start_days * 10).tointeger();
		consist.start_tiles10 = (cruise / 2 * start_days * 24 / 664 * 10).tointeger();
		consist.ok = climbs(consist, Util.greater(1, consist.tiles / 5));
	}

	/* Days to run `tiles` of track, the first stretch at half speed while accelerating. */
	function runDays(consist, tiles) {
		local start = consist.start_tiles10 / 10;
		local far = tiles > start ? tiles - start : 0;
		local near = tiles < start ? tiles : start;
		return Econ.travelDays(far, consist.cruise) + Econ.travelDays(near, consist.cruise / 2);
	}

	/* ---- costs of the line itself ---- */

	function buildCost(rail_type, cargo, distance, single) {
		local piece = AIRail.GetBuildCost(rail_type, AIRail.BT_TRACK);
		local clearing = Bank.priced(216);
		local cost = (2 * piece + clearing) * 2 * distance + 220 * piece;
		if (Cargos.isTownMade(cargo)) cost += Bank.priced(5000);
		if (single) cost /= 2;
		return cost * cost_scale / 100;
	}

	function upkeep(rail_type, distance, single) {
		local per_tile = AIRail.GetMaintenanceCostFactor(rail_type) * 4;
		if (Rules.infra_upkeep) {
			local pieces = AIInfrastructure.GetRailPieceCount(Bank.me, rail_type);
			local monthly = AIInfrastructure.GetMonthlyRailCosts(Bank.me, rail_type);
			if (pieces > 0 && monthly > 0) per_tile = monthly * 12 * 5 / 2 / pieces;
		}
		local cost = per_tile * distance;
		return single ? cost / 2 : cost;
	}

	/*
	 * Days of the AI's time a line takes. Laying track is quick; what a line
	 * costs in time is mostly finding its sites and waiting for its trains,
	 * so length counts for little.
	 */
	function buildDays(distance, single) {
		return single ? 130 + distance / 8 : 180 + distance / 4;
	}

	/* What the company can put into a line it has not started yet. */
	function purse(yearly_upkeep) {
		local budget = Econ.budget(yearly_upkeep);
		if (Lines.all.len() == 0) budget = Util.lesser(budget, Bank.reach() - Bank.priced(20000));
		return budget;
	}

	/*
	 * A place can be served by one line only, so a small line on a good source
	 * wastes it. The poorer the company, the less that matters next to the
	 * return on the money; as it grows, lines that earn much count for more.
	 */
	function sizeBonus(income) {
		local wealth = Bank.yearNet() / 1500000.0;
		if (wealth <= 0 || income <= 0) return 1.0;
		if (wealth > 1) wealth = 1.0;
		return pow(income / 100000.0, 0.5 * wealth);
	}

	/* ---- pricing one design ---- */

	/*
	 * What pricing needs that is the same for every design of one quote: the
	 * train slots left, how much the size of a line counts, and, filled in as
	 * rail types and track kinds come up, [track cost, upkeep, purse]. Read
	 * once per quote, where price() used to ask for all of it again for each
	 * of the dozen designs it is shown.
	 */
	function frameFor(shape) {
		local wealth = Bank.yearNet() / 1500000.0;
		if (wealth > 1) wealth = 1.0;
		return {
			slots = Rules.slotsLeft(AIVehicle.VT_RAIL) + (("own_trains" in shape) ? shape.own_trains : 0),
			wealth = wealth,
			costs = {}
		};
	}

	/*
	 * Fill a quote for `consist` on single or double track. `loads` lists,
	 * in the order of consist.parts, [supply a month, extra income per unit].
	 * `shape` may hold path_tiles (real track length), platform_tiles,
	 * own_trains (trains the line already has), free = true to skip the
	 * budget (the line exists already) and measured = true when the supply
	 * was observed at the station rather than estimated for the place.
	 * Returns the scored quote, or null when the design does not work.
	 */
	function price(q, consist, single, loads, shape, frame = null) {
		if (!consist.ok || consist.total_capacity <= 0) return null;
		if (frame == null) frame = frameFor(shape);
		local path = ("path_tiles" in shape) ? shape.path_tiles : q.distance;
		local load_days = q.two_way ? 8 : 4;
		local cruise_days = runDays(consist, path) * consist.wear / 100;
		if (cruise_days < 1) cruise_days = 1;
		local round_trip = 2 * (cruise_days + load_days);
		local steady = Econ.steadyRating(consist.top);
		local seats = consist.total_capacity;
		/* Planned figures for towns are what the whole town makes; a measured supply is taken as it is. */
		local share = ("measured" in shape) ? 100 : town_share;
		local supply = 0;
		foreach (index, part in consist.parts) {
			supply += Cargos.isTownMade(part.cargo) ? loads[index][0] * share / 100 : loads[index][0];
		}
		if (supply < 1) supply = 1;

		local free = "free" in shape;
		local slot = consist.rail_type * 2 + (single ? 1 : 0);
		local costs = frame.costs;
		local row;
		if (slot in costs) {
			row = costs[slot];
		} else {
			local yearly = upkeep(consist.rail_type, q.distance, single);
			row = [buildCost(consist.rail_type, q.cargo, q.distance, single), yearly, free ? 0 : purse(yearly)];
			costs[slot] <- row;
		}
		q.track_cost <- row[0];
		q.build_cost = row[0];
		q.upkeep = row[1];
		q.build_days = buildDays(q.distance, single);
		/* What a feeder brings has to be carried on: count the trains that takes on the fed line. */
		if (q.transit_extra > 0 && !free) {
			local onward_trip = 2 * q.transit_extra + 8;
			q.build_cost += consist.price * (supply * 12 * steady / 255) / Util.greater(1, seats * 365 / onward_trip);
		}

		/* How many trains the track and the stations can take. */
		local fleet_max = 1;
		if (!single) {
			local platform = ("platform_tiles" in shape) ? shape.platform_tiles : consist.tiles;
			local throat = (runDays(consist, platform + 7) + 2) * 10 / 7;
			fleet_max = Util.greater(1, round_trip / throat);
		}
		if (fleet_max > frame.slots) fleet_max = frame.slots;
		if (!free) {
			local affordable = (row[2] - q.build_cost) / consist.price;
			if (fleet_max > affordable) fleet_max = affordable;
		}
		if (fleet_max < 1) return null;

		/* Trains for the rated supply; one more only if the cargo it would otherwise leave is worth it. */
		local fleet = 1;
		local rated = supply * steady / 255.0;
		if (!single) {
			local need = rated * round_trip / (30.0 * seats);
			fleet = need.tointeger();
			if (need - fleet > 0.35 || fleet < 1) fleet++;
			if (fleet > fleet_max) fleet = fleet_max;
		}
		local away = 2 * cruise_days + load_days;
		local wait;
		local found = seats;   /* what a train meets at the far end of a two-way line */
		if (fleet == 1) {
			/* A lone train: the rating sags while it is away and recovers while it loads. */
			local faded = steady - Util.lesser(130, Util.greater(0, away - 7) * 4 / 5);
			local pile = Econ.pileUp(supply, faded, consist.top, away);
			wait = Econ.fillDays(supply, pile[0], steady, seats - pile[1]);
			found = pile[1];
		} else {
			/* Several trains share what the source gives: each waits its turn for a load. */
			wait = (fleet * seats * 30 / rated).tointeger() - away;
			if (q.two_way) found = Econ.pileUp(supply, steady, consist.top, (away + Util.greater(wait, load_days)) / fleet)[1];
		}
		if (wait < load_days) wait = load_days;

		/* Cargo ages on board while the train waits for the rest of its load. */
		local transit = cruise_days + q.transit_extra + (wait - load_days) / 2;
		local out = 0;
		local back = 0;
		foreach (index, part in consist.parts) {
			local unit = AICargo.GetCargoIncome(part.cargo, q.pay_distance, transit);
			if (part.cargo == q.cargo) q.unit_income <- unit;
			out += (unit + loads[index][1]) * part.capacity;
			back += unit * part.capacity;
		}
		if (!q.two_way) back = 0;
		else if (found < seats) back = (back * (found.tofloat() / seats)).tointeger();

		q.engine <- consist.engine;
		q.design <- consist;
		q.single <- single;
		q.capacity <- consist.capacity;
		q.total_capacity <- seats;
		q.price = consist.price;
		q.running = consist.running;
		q.speed <- consist.top;
		q.rating <- steady;
		q.cruise_days <- cruise_days;
		q.load_days <- load_days;
		q.wait_days <- wait;
		q.trip_days <- round_trip;
		q.fleet = fleet;
		q.fleet_max = fleet_max;
		q.line_capacity <- seats * fleet_max * 30 / round_trip;
		q.trip_income <- out + back;
		Econ.score(q);
		/* Track is money gone for good: a line must earn it back within a few years, whatever else is scarce. */
		if (q.roi < MIN_ROI && q.value > 0) q.value = 0;
		else if (Econ.goal == Econ.GOAL_CAPITAL && q.value > 0) {
			/* sizeBonus(), with the company's wealth read once per quote */
			local wealth = frame.wealth;
			local bonus = (wealth <= 0 || q.income <= 0) ? 1.0 : pow(q.income / 100000.0, 0.5 * wealth);
			q.value = (q.value * bonus).tointeger();
		}
		return q;
	}

	/* ---- the search ---- */

	/* Split `count` wagons over the cargos in proportion to the wagon loads each offers a month. */
	function shareWagons(wagons, cargos, supplies, count) {
		if (cargos.len() == 1 || count < 2) return [[wagons[0], cargos[0], count]];
		local weights = [];
		local total = 0.0;
		foreach (index, cargo in cargos) {
			local weight = supplies[index].tofloat() / Util.greater(1, Stock.capacity(wagons[index], cargo));
			weights.append(weight);
			total += weight;
		}
		local parts = [];
		local used = 0;
		for (local i = 1; i < cargos.len(); i++) {
			local share = Util.roundToInt(count * weights[i] / total);
			if (share < 1) share = 1;
			if (used + share > count - 1) share = count - 1 - used;
			if (share < 1) continue;
			parts.append([wagons[i], cargos[i], share]);
			used += share;
		}
		parts.insert(0, [wagons[0], cargos[0], count - used]);
		return parts;
	}

	/* The wagons a locomotive would pull for the wanted cargos; null when the main cargo cannot be carried. */
	function wagonSet(loco, cargos, supplies, share) {
		local rail_type = Stock.railFor(loco);
		local set = { wagons = [], cargos = [], supplies = [], total = 0 };
		foreach (index, cargo in cargos) {
			local wagon = Stock.wagonFor(cargo, rail_type);
			if (wagon == -1 || Stock.misfit(loco, wagon)) {
				if (index == 0) return null;
				continue;
			}
			set.wagons.append(wagon);
			set.cargos.append(cargo);
			set.supplies.append(supplies[index]);
			set.total += Cargos.isTownMade(cargo) ? supplies[index] * share / 100 : supplies[index];
		}
		return set;
	}

	/*
	 * The best design for a flow. `hints` may hold:
	 *   single          true / false to force the kind of track
	 *   extras          [{ cargo, supply }] carried along with the main cargo
	 *   platform_tiles  longest train the stations take
	 *   path_tiles      real track length
	 *   climb           steepest climb of the real track, in slope tiles under one train
	 *   wide            look at more locomotive types (the final design of a line)
	 *   keep            locomotive type to consider whatever its rank
	 *   free, own_trains, measured   see price()
	 * `context` holds the chain fields of the quote (pay_distance, cascade, ...).
	 */
	function best(cargo, distance, supply, two_way, hints, context = null) {
		local cargos = [cargo];
		local supplies = [supply];
		if ("extras" in hints) {
			foreach (extra in hints.extras) {
				cargos.append(extra.cargo);
				supplies.append(extra.supply);
			}
		}
		local limit = Util.lesser(Rules.max_train_tiles, Rules.station_spread);
		if ("platform_tiles" in hints) limit = Util.lesser(limit, hints.platform_tiles);
		local climb = ("climb" in hints) ? hints.climb : 0;
		local forced = ("single" in hints) ? hints.single : null;
		local types = ("wide" in hints) ? 2 * LOCO_TYPES : LOCO_TYPES;
		local keep = ("keep" in hints) ? hints.keep : -1;
		local load_days = two_way ? 8 : 4;
		local share = ("measured" in hints) ? 100 : town_share;

		local thrifty = forced == null && Econ.goal == Econ.GOAL_CAPITAL;
		/* Every design starts from the same blank quote and is priced against the same money. */
		local proto = Econ.blank("rail", cargo, distance, supply, two_way);
		if (context != null) {
			foreach (field, value in context) proto[field] <- value;
		}
		local frame = frameFor(hints);
		local winner = null;
		local top_value = 0;
		local top_merit = 0;
		foreach (rank, loco in Stock.locosFor(cargo)) {
			if (loco != keep) {
				/* Clearly weaker types are not worth the opcodes. */
				local merit = Stock.locoMerit(loco, Util.greater(Bank.reach(), 50000));
				if (rank == 0) top_merit = merit;
				if (rank >= types || merit * 3 < top_merit) continue;
			}
			local set = wagonSet(loco, cargos, supplies, share);
			if (set == null) continue;
			local loco_units = Stock.length(loco);
			local wagon_units = Stock.length(set.wagons[0]);
			local each = Util.greater(1, Stock.capacity(set.wagons[0], cargo));

			/* Roughly the wagons one lone train fills in a round trip. */
			local trip = 2 * (Econ.travelDays(distance, Stock.fact(loco).speed * 3 / 4) + load_days);
			local fitting = set.total * 6 / 10 * trip / 30 / each + 1;

			for (local count = 1; count <= 3; count++) {
				local most = (limit * 16 - count * loco_units) / wagon_units;
				if (most < 1) break;
				/* The longest train, the one a lone train fills, and one between. */
				local counts = [most];
				if (fitting < most) counts.append(fitting);
				if (fitting < most - 2) counts.append((fitting + most) / 2);
				local able = false;
				local weak = false;
				foreach (wagon_count in counts) {
					local consist = compose(loco, count, shareWagons(set.wagons, set.cargos, set.supplies, wagon_count));
					if (!consist.ok || (climb > 0 && !climbs(consist, climb))) continue;
					able = true;
					if (!consist.brisk) weak = true;
					local turn = 2 * (runDays(consist, distance) * consist.wear / 100 + load_days);
					local trains = set.total * 7 / 10 * turn / 30 * 10 / consist.total_capacity;   /* tenths */
					foreach (single in [true, false]) {
						if (forced != null && forced != single) continue;
						/* Double track only pays once a lone train cannot take the supply. */
						if (forced == null && !single && trains < 12) continue;
						local q = clone proto;
						local loads = [];
						foreach (index, part in consist.parts) loads.append([supplyOf(set, part.cargo), index == 0 ? q.cascade : 0]);
						if (price(q, consist, single, loads, hints, frame) == null) continue;
						if (loads.len() > 1) q.loads <- loads;
						/* While money is short a second track has to earn its place clearly. */
						local merit = (single || !thrifty) ? q.value : q.value * 85 / 100;
						if (winner == null || merit > top_value) {
							winner = q;
							top_value = merit;
						}
					}
				}
				/* More locomotives only when this many cannot pull the train, or not near its top speed. */
				if (able && (!weak || count >= 2)) break;
			}
			Duty.pulse();
		}
		return winner;
	}

	function supplyOf(set, cargo) {
		foreach (index, own in set.cargos) {
			if (own == cargo) return set.supplies[index];
		}
		return 0;
	}

	/* Re-price a quote after the planner changed its distance, supply or chain fields. */
	function reprice(q) {
		local loads = [[q.supply, q.cascade]];
		if ("loads" in q) {
			for (local i = 1; i < q.loads.len(); i++) loads.append(q.loads[i]);
		}
		local shape = ("shape" in q) ? q.shape : {};
		if (price(q, q.design, q.single, loads, shape) != null) return q;
		/* Not affordable or not workable any more: leave a quote nobody will pick. */
		q.income <- -1;
		q.roi <- -1;
		q.pace <- -1;
		q.value <- -1;
		return q;
	}
}
