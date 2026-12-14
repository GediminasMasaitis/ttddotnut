/*
 * ttddotnut - economy/econ.nut
 * The shared arithmetic of route appraisal.
 *
 * A "quote" is a plain table describing one way to serve a cargo flow with one
 * transport mode: the vehicle design, how many vehicles, what it costs and
 * what it earns. Every mode fills in the same core fields, Econ turns them
 * into yearly income and a single figure of merit (`value`).
 *
 * Core fields of a quote (all money in today's prices, time in days):
 *   mode            "rail" | "road" | "air" | "water"
 *   cargo           main cargo
 *   supply          cargo units a month offered at the source
 *   distance        tiles between the two stations
 *   pay_distance    tiles the cargo is paid for (differs for feeders)
 *   two_way         both ends produce and accept the cargo
 *   engine          engine id (the locomotive for trains)
 *   capacity        units of the main cargo one vehicle carries
 *   price           one complete vehicle
 *   running         yearly running cost of one vehicle
 *   speed           cruise speed, km/h
 *   rating          station rating (0..255) the design can sustain
 *   cruise_days     one-way travel time
 *   load_days       time to load or unload at a station
 *   wait_days       time spent at the source until full (>= load_days)
 *   fleet           vehicles needed for `supply`
 *   fleet_max       vehicles the line can take
 *   line_capacity   units a month the infrastructure can move
 *   build_cost      one-off infrastructure cost
 *   upkeep          yearly infrastructure cost
 *   build_days      time the AI needs to build it
 *   transit_extra   days the cargo spends on other legs (feeders)
 *   cascade         extra income per delivered unit earned further down a chain
 *   onward_cost     running cost per unit caused on the line that is fed
 *   onward_fleet    vehicles the fed line needs in addition
 *   trip_income     income of one round trip of one vehicle
 *   unit_income     income per unit of main cargo delivered
 *   vehicle_income  yearly net income of one vehicle
 *   income          yearly net income of the whole line
 *   roi             income per 1000 invested, per year
 *   value           figure of merit under the current goal
 */

Econ <- {
	/* What the company is short of decides how plans are compared. */
	GOAL_CAPITAL = 0,      /* money is scarce: rank by return on investment */
	GOAL_PACE = 1,         /* money is plentiful: rank by income per day of building */
	goal = 0,

	/* The rating ladder of pileUp(): days a rung lasts (normal and slow), and the rating bonus on it. */
	PILE_SPANS = [7.0, 8.0, 15.0, 22.0, 100000.0],
	PILE_SLOW = [28.0, 32.0, 60.0, 88.0, 400000.0],
	PILE_BOOSTS = [130, 95, 50, 25, 0],

	/* Days to cover `tiles` at `speed` km/h. */
	function travelDays(tiles, speed) {
		if (speed < 1) speed = 1;
		local days = tiles * 664 / speed / 24;
		return days < 1 ? 1 : days;
	}

	/* Tiles covered in `days` at `speed` km/h. */
	function tilesIn(days, speed) {
		return days * speed * 24 / 664;
	}

	/* --- station rating model, on the game's 0..255 scale --- */

	function speedBonus(speed) {
		local capped = speed > 255 ? 255 : speed;
		local bonus = (capped - 85) / 4;
		return bonus < 0 ? 0 : bonus;
	}

	/* Rating a station settles at when it is served often and holds little cargo. */
	function steadyRating(speed) {
		return 170 + speedBonus(speed);
	}

	/*
	 * Cargo that piles up at a station left alone for `interval` days, starting
	 * at `rating`. Returns [rating at the end, units waiting].
	 */
	function pileUp(monthly, rating, speed, interval, slow_ladder = false) {
		local spans = slow_ladder ? PILE_SLOW : PILE_SPANS;
		local boosts = PILE_BOOSTS;
		local stock = 0.0;
		local r = rating.tofloat();
		local left = interval.tofloat();
		/* speedBonus(), in place */
		local base = ((speed > 255 ? 255 : speed) - 85) / 4;
		if (base < 0) base = 0;
		/* The numbers of the usual case, in locals: a literal costs an instruction each time it is used. */
		local zero = 0;
		local rungs = 5;
		local little = 100;
		local lift = 40;
		local pace = 0.8;
		local two = 2;
		local full = 255;
		local month = 30;
		local poor = 64;
		for (local i = zero; i < rungs && left > zero; i++) {
			local span = spans[i];
			if (span > left) span = left;
			/* The rating also moves with the cargo waiting: +40 up to 100 units, +30, +10, 0, -35, and -90 above 1500. */
			local held = stock.tointeger();
			local target = base + boosts[i];
			if (held <= little) target += lift;
			else if (held <= 300) target += 30;
			else if (held <= 600) target += 10;
			else if (held > 1500) target -= 90;
			else if (held > 1000) target -= 35;
			local before = r;
			local gap = target - r;
			local reachable = span * pace;
			if (abs(gap) <= reachable) r = target.tofloat();
			else r += gap > zero ? reachable : -reachable;
			stock += span * (before + r) / two / full * monthly / month;
			if (target <= poor) {
				if (stock >= 200) stock -= 3 * span;
				else if (stock >= 100) stock -= 2 * span;
				if (stock < 0) stock = 0;
			}
			left -= span;
		}
		return [r.tointeger(), stock.tointeger()];
	}

	/* Days until `missing` more units have arrived while a vehicle keeps loading. */
	function fillDays(monthly, rating, steady, missing) {
		if (missing <= 0) return 0;
		local daily = monthly / 30.0;
		if (daily <= 0) return 10000;
		local r0 = rating / 255.0;
		local r1 = steady / 255.0;
		if (r0 < 0.05) r0 = 0.05;
		local climb_days = abs(r1 - r0) / 0.0031;
		local during_climb = (r0 + r1) / 2 * climb_days * daily;
		if (missing < during_climb) return (missing / (((r0 + r1) / 2) * daily)).tointeger() + 1;
		return (climb_days + (missing - during_climb) / (r1 * daily)).tointeger() + 1;
	}

	/* --- sizing for vehicles that run singly (road, air, water) --- */

	/*
	 * From capacity, timing and supply work out the fleet, the wait for a full
	 * load and the income of one round trip. Needs: supply, rating, capacity,
	 * cruise_days, load_days, fleet_max, line_capacity, pay_distance, two_way.
	 */
	function sizeSimple(q) {
		local trip = 2 * (q.cruise_days + q.load_days);
		if (trip < 1) trip = 1;
		q.trip_days <- trip;
		local rated = q.supply * q.rating / 255.0;
		local moved = rated < q.line_capacity ? rated : q.line_capacity.tofloat();
		local fleet = (moved * 12 * trip / (365.0 * q.capacity)).tointeger() + 1;
		if (fleet > q.fleet_max) fleet = q.fleet_max;
		if (fleet < 1) fleet = 1;
		q.fleet <- fleet;

		local headway = (2 * q.cruise_days + q.load_days) / fleet.tofloat();
		local per_visit;
		local wait;
		if (headway <= 10) {
			per_visit = rated * trip / 30 / fleet;
			local missing = q.capacity - per_visit;
			wait = missing > 0 && rated > 0 ? missing * 30 / rated : 0;
		} else {
			/*
			 * A vehicle that fills up at once and leaves does not bring the
			 * rating back to its best: look for the level it settles at.
			 */
			local start = q.rating;
			for (local round = 0; round < 4; round++) {
				local pile = pileUp(q.supply, start, ("rated_speed" in q) ? q.rated_speed : q.speed, trip / fleet, q.mode == "water");
				per_visit = pile[1];
				wait = fillDays(q.supply, pile[0], q.rating, q.capacity - per_visit);
				local next = pile[0] + (wait > q.load_days ? wait : q.load_days) * 4 / 5;
				if (next > q.rating) next = q.rating;
				if (next >= start - 2) break;
				start = next;
			}
		}
		if (wait < q.load_days) wait = q.load_days;
		q.wait_days <- wait.tointeger();

		local unit = AICargo.GetCargoIncome(q.cargo, q.pay_distance, q.cruise_days + q.transit_extra);
		q.unit_income <- unit;
		local out = (unit + q.cascade) * q.capacity;
		local back = 0;
		if (q.two_way) {
			local load = per_visit < q.capacity ? per_visit : q.capacity;
			back = (unit * load).tointeger();
		}
		q.trip_income <- out + back;
		q.yearly_units <- 0;
	}

	/* --- from trip income to yearly income and the figure of merit --- */

	function score(q) {
		/* Where vehicles fill up at both ends they wait at both. */
		local cycle = 2 * q.cruise_days + q.wait_days + (("fills_both" in q) && q.fills_both ? q.wait_days : q.load_days);
		if (cycle < 1) cycle = 1;
		local carried = ("total_capacity" in q) ? q.total_capacity : q.capacity;
		local delivered = carried * q.fleet * 365 / cycle;
		q.yearly_units <- delivered;
		q.vehicle_income <- q.trip_income * 365 / cycle - q.running;
		q.income <- q.vehicle_income * q.fleet - q.upkeep - (q.onward_cost * delivered).tointeger();

		local idle = q.cruise_days + q.wait_days;
		local forgone;
		if (q.two_way) {
			forgone = q.income / 2 * idle / 365 + q.income / 2 * (2 * q.cruise_days + q.load_days + q.wait_days) / 365;
		} else {
			forgone = q.income * idle / 365;
		}
		if (forgone < 0) forgone = 0;
		local outlay = q.price * q.fleet + q.build_cost + forgone;
		if (outlay < 1) outlay = 1;
		q.outlay <- outlay;
		q.roi <- q.income * 1000 / outlay;
		local days = q.build_days + 3 * q.fleet;
		if (days < 1) days = 1;
		q.pace <- q.income / days;
		q.value <- (goal == GOAL_PACE) ? q.pace : q.roi;
		return q.value;
	}

	/* The fields every quote starts with, so models only set what differs. */
	function blank(mode, cargo, distance, supply, two_way) {
		return {
			mode = mode,
			cargo = cargo,
			supply = supply,
			distance = distance,
			pay_distance = distance,
			two_way = two_way,
			transit_extra = 0,
			cascade = 0,
			onward_cost = 0,
			onward_fleet = 0,
			upkeep = 0,
			build_cost = 0,
			build_days = 100,
			fleet = 1,
			fleet_max = 1,
			running = 0,
			price = 0
		};
	}

	function describe(q) {
		return q.mode + " " + Cargos.label(q.cargo) + " d" + q.distance + " p" + q.supply
			+ (q.two_way ? " <>" : " >") + " x" + q.fleet + " " + AIEngine.GetName(q.engine)
			+ " income " + q.income + " outlay " + q.outlay + " roi " + q.roi + " value " + q.value;
	}

	/*
	 * How much money a new line may count on: what can be spent now plus five
	 * years of the current operating profit.
	 */
	function budget(yearly_upkeep = 0) {
		local profit = Bank.yearNet() - yearly_upkeep;
		if (profit < 0) profit = 0;
		return Bank.reach() + 5 * profit;
	}
}
