/*
 * ttddotnut - rail/stock.nut
 * The rolling stock catalogue: which locomotives and wagons can be bought,
 * their figures, and what was learnt about them from trains really built
 * (vehicle lengths, capacities after a refit, pairs that refuse to couple).
 */

Stock <- {
	UNIT = 8,              /* assumed vehicle length (1/16 tile) until one was measured */
	KEEP_DAYS = 120,       /* the lists are rebuilt this often */

	facts = null,          /* engine -> figures read from the game */
	lengths = null,        /* engine -> measured length, 1/16 tile */
	loads = null,          /* "engine:cargo" -> measured capacity */
	misfits = null,        /* "loco:wagon" -> true: the pair cannot run together */
	wagon_picks = null,    /* "cargo:rail_type" -> wagon engine, or -1 */
	loco_lists = null,     /* "cargo" -> locomotives that can haul it, best first */
	rails = null,          /* engine -> rail type it should run on */
	depot = -1,            /* one of our depots, for exact capacity queries */
	stamp = 0,
	version = 0,           /* goes up whenever a figure changes that train designs were based on */

	function setup() {
		lengths = {};
		loads = {};
		misfits = {};
		flush();
	}

	/* Forget everything that can change when engines come and go. */
	function flush() {
		facts = {};
		wagon_picks = {};
		loco_lists = {};
		rails = {};
		stamp = AIDate.GetCurrentDate();
		version++;
	}

	function fresh() {
		if (AIDate.GetCurrentDate() - stamp > KEEP_DAYS) flush();
	}

	/* ---- per-engine figures ---- */

	function fact(engine) {
		if (engine in facts) return facts[engine];
		local wagon = AIEngine.IsWagon(engine);
		local entry = {
			wagon = wagon,
			speed = AIEngine.GetMaxSpeed(engine),
			weight = AIEngine.GetWeight(engine),
			price = AIEngine.GetPrice(engine),
			running = AIEngine.GetRunningCost(engine),
			capacity = AIEngine.GetCapacity(engine),
			cargo = AIEngine.GetCargoType(engine),
			power = wagon ? 0 : AIEngine.GetPower(engine),
			pull = wagon ? 0 : AIEngine.GetMaxTractiveEffort(engine),
			reliability = wagon ? 100 : AIEngine.GetReliability(engine),
			life = wagon ? 0 : AIEngine.GetMaxAge(engine)
		};
		if (entry.capacity < 0) entry.capacity = 0;
		facts[engine] <- entry;
		return entry;
	}

	function length(engine) {
		return (engine in lengths) ? lengths[engine] : UNIT;
	}

	/* A real vehicle showed its length. Returns true when that is news. */
	function learnLength(engine, units) {
		if (units <= 0 || length(engine) == units) return false;
		lengths[engine] <- units;
		version++;
		return true;
	}

	/* Units of `cargo` one vehicle of this type holds. */
	function capacity(engine, cargo) {
		local slot = engine + ":" + cargo;
		if (slot in loads) return loads[slot];
		local known = fact(engine);
		if (depot != -1 && AIRail.IsRailDepotTile(depot) && AICompany.IsMine(AITile.GetOwner(depot))) {
			local exact = AIVehicle.GetBuildWithRefitCapacity(depot, engine, cargo);
			if (exact >= 0) {
				loads[slot] <- exact;
				return exact;
			}
		}
		/* Without a depot to ask, a refit is assumed to keep the capacity. */
		if (known.cargo == cargo || AIEngine.CanRefitCargo(engine, cargo)) return known.capacity;
		return 0;
	}

	function learnCapacity(engine, cargo, units) {
		if (units <= 0 || capacity(engine, cargo) == units) return;
		loads[engine + ":" + cargo] <- units;
		version++;
	}

	function misfit(loco, wagon) {
		return (loco + ":" + wagon) in misfits;
	}

	function banPair(loco, wagon) {
		misfits[loco + ":" + wagon] <- true;
		version++;
	}

	/* ---- rail types ---- */

	function railSpeed(rail_type) {
		local limit = AIRail.GetMaxSpeed(rail_type);
		return limit <= 0 ? 10000 : limit;
	}

	/*
	 * The rail type a locomotive should get: among those it has power on, the
	 * one that lets it run fastest, the cheaper track on a tie.
	 */
	function railFor(engine) {
		if (engine in rails) return rails[engine];
		local best = AIEngine.GetRailType(engine);
		local best_speed = -1;
		local best_cost = 0;
		local own_speed = AIEngine.GetMaxSpeed(engine);
		foreach (rail_type, _ in AIRailTypeList()) {
			if (!AIRail.IsRailTypeAvailable(rail_type) || !AIEngine.HasPowerOnRail(engine, rail_type)) continue;
			local speed = Util.lesser(own_speed, railSpeed(rail_type));
			local cost = AIRail.GetBuildCost(rail_type, AIRail.BT_TRACK);
			if (speed > best_speed || (speed == best_speed && cost < best_cost)) {
				best = rail_type;
				best_speed = speed;
				best_cost = cost;
			}
		}
		rails[engine] <- best;
		return best;
	}

	/* ---- choosing wagons and locomotives ---- */

	/* The wagon to carry `cargo` on `rail_type`: fast first, then roomy, then cheap. */
	function wagonFor(cargo, rail_type) {
		fresh();
		local slot = cargo + ":" + rail_type;
		if (slot in wagon_picks) {
			local known = wagon_picks[slot];
			if (known == -1 || AIEngine.IsBuildable(known)) return known;
		}
		local best = -1;
		local best_score = -1;
		local list = AIEngineList(AIVehicle.VT_RAIL);
		list.Valuate(AIEngine.IsWagon);
		list.KeepValue(1);
		list.Valuate(AIEngine.CanRefitCargo, cargo);
		list.KeepValue(1);
		list.Valuate(AIEngine.CanRunOnRail, rail_type);
		list.KeepValue(1);
		foreach (engine, _ in list) {
			if (!AIEngine.IsBuildable(engine)) continue;
			local units = capacity(engine, cargo);
			if (units <= 0) continue;
			local known = fact(engine);
			local speed = Util.lesser(known.speed <= 0 ? 10000 : known.speed, railSpeed(rail_type));
			local score = Util.lesser(speed, 1000) * 100000 + Util.lesser(999, units * 8 / length(engine)) * 100 - Util.lesser(99, known.price / 100);
			if (score > best_score) {
				best = engine;
				best_score = score;
			}
		}
		wagon_picks[slot] <- best;
		return best;
	}

	/* A rough figure of how well a locomotive would do: speed, pull and affordability. */
	function locoMerit(engine, money) {
		local known = fact(engine);
		local wear = Rules.breakdowns == 0 ? 100 : known.reliability / Rules.breakdowns;
		local muscle = Util.lesser(Util.lesser(5000, 10 * known.pull), known.power);
		local spare = money - (known.price + 5 * known.running);
		if (spare < money / 10) spare = money / 10;
		return known.speed * (100 + wear) / 200 * muscle / 100 * (spare / 1000) / Util.greater(1, money / 1000);
	}

	/*
	 * Locomotives able to haul `cargo`, most promising first. Engines with a
	 * hold of their own only qualify when that hold can take the cargo.
	 */
	function locosFor(cargo) {
		fresh();
		if (cargo in loco_lists) return loco_lists[cargo];
		local money = Util.greater(Bank.reach(), 50000);
		local rows = [];
		local list = AIEngineList(AIVehicle.VT_RAIL);
		list.Valuate(AIEngine.IsWagon);
		list.KeepValue(0);
		list.Valuate(AIEngine.IsBuildable);
		list.KeepValue(1);
		foreach (engine, _ in list) {
			local known = fact(engine);
			if (known.power <= 0 || known.speed <= 0) continue;
			if (known.capacity > 0 && known.cargo != cargo && !AIEngine.CanRefitCargo(engine, cargo)) continue;
			if (wagonFor(cargo, railFor(engine)) == -1 && known.capacity <= 0) continue;
			rows.append({ engine = engine, merit = locoMerit(engine, money) });
		}
		Util.sortDescending(rows, "merit");
		local out = [];
		foreach (row in rows) out.append(row.engine);
		loco_lists[cargo] <- out;
		return out;
	}

	function pack() {
		return { lengths = lengths, loads = loads, misfits = misfits, depot = depot };
	}

	function unpack(data) {
		if (data == null) return;
		lengths = data.lengths;
		loads = data.loads;
		misfits = data.misfits;
		depot = data.depot;
	}
}
