/*
 * ttddotnut - transport/fleet_line.nut
 * FleetLine: a line run by independent vehicles that share one order list -
 * road vehicles, aircraft and ships. It owns the everyday work: buying the
 * first vehicles, adding more while cargo waits, withdrawing idle or
 * loss-making ones, changing to a better engine, pausing when the destination
 * stops accepting, and the yearly look at the books.
 *
 * A mode's line class derives from this and supplies:
 *   src_depot / dst_depot   depot (or hangar) tiles; dst_depot may be -1
 *   function orderBase()    flags put on every order (road: non-stop)
 *   function midpoints()    tiles visited between the stations (buoys...), or []
 *   function jammed()       true when vehicles are queuing and no more should be added
 *   function trimIdle(tight) withdraw vehicles that stand around; returns how many
 *   function redesign()     a fresh quote for this line as it is now, or null
 *   function tearDown()     remove infrastructure only this line used
 */

class FleetLine extends Line {
	src_depot = -1;
	dst_depot = -1;
	visit_depots = false;      /* call at a depot before each station (road) */
	service_stops = true;      /* add service-if-needed depot orders when vehicles break down */
	full_load_dst = false;     /* two-way lines: wait for a full load at the far end too */
	results = null;            /* yearly net results, oldest first */
	sold_profit = 0;           /* this year's profit of vehicles already sold */
	sold_year = 0;
	reviewed_year = 0;
	design_date = 0;
	pass = 0;                  /* counts tend() calls; spreads the rarer checks */
	waiting_for_supply = false;
	refusals = 0;              /* checks in a row at which the destination did not accept */

	constructor() {
		::Line.constructor();
		results = [];
	}

	/* ---- hooks, overridden by the modes ---- */

	function orderBase() { return AIOrder.OF_NONE; }
	function midpoints() { return []; }
	function jammed() { return false; }
	function trimIdle(tight) { return 0; }
	function redesign() { return null; }

	/* ---- orders ---- */

	function stationOrder(vehicle, tile, flags) {
		if (!AITile.IsStationTile(tile)) flags = orderBase();
		if (!AIOrder.AppendOrder(vehicle, tile, flags)) {
			Log.warn("order refused for " + label() + ": " + AIError.GetLastErrorString());
			return false;
		}
		return true;
	}

	function writeOrders(vehicle) {
		local base = orderBase();
		local wear = Rules.breakdowns > 0;
		local src = AIBaseStation.GetLocation(src_station);
		local dst = AIBaseStation.GetLocation(dst_station);
		local via = midpoints();

		if (visit_depots && src_depot != -1) AIOrder.AppendOrder(vehicle, src_depot, base);
		if (!stationOrder(vehicle, src, base | AIOrder.OF_FULL_LOAD_ANY)) return false;
		if (service_stops && wear && src_depot != -1) AIOrder.AppendOrder(vehicle, src_depot, base | AIOrder.OF_SERVICE_IF_NEEDED);
		foreach (tile in via) AIOrder.AppendOrder(vehicle, tile, base);

		if (dst_depot != -1 && visit_depots) AIOrder.AppendOrder(vehicle, dst_depot, base);
		local unload;
		if (feeds != -1) unload = AIOrder.OF_TRANSFER | AIOrder.OF_NO_LOAD;
		else if (two_way) unload = full_load_dst ? AIOrder.OF_FULL_LOAD_ANY : AIOrder.OF_NONE;
		else unload = AIOrder.OF_UNLOAD | AIOrder.OF_NO_LOAD;
		if (!stationOrder(vehicle, dst, base | unload)) return false;
		if (service_stops && wear && dst_depot != -1) AIOrder.AppendOrder(vehicle, dst_depot, base | AIOrder.OF_SERVICE_IF_NEEDED);
		for (local i = via.len() - 1; i >= 0; i--) AIOrder.AppendOrder(vehicle, via[i], base);
		return AIOrder.GetOrderCount(vehicle) >= 2;
	}

	/* Point a vehicle built at the far end at the far station first. */
	function startAtFarEnd(vehicle) {
		local dst = AIBaseStation.GetLocation(dst_station);
		for (local i = 0; i < AIOrder.GetOrderCount(vehicle); i++) {
			if (AIOrder.IsGotoStationOrder(vehicle, i) && AIStation.GetStationID(AIOrder.GetOrderDestination(vehicle, i)) == dst_station) {
				AIOrder.SkipToOrder(vehicle, i);
				return;
			}
		}
	}

	/* ---- buying vehicles ---- */

	function template() {
		if (quote == null) return -1;
		foreach (vehicle, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.GetEngineType(vehicle) == quote.engine && !AIVehicle.IsStoppedInDepot(vehicle)) return vehicle;
		}
		return -1;
	}

	/* Alternate between the two depots so a two-way line fills from both ends. */
	function buildAtFarEnd() {
		return two_way && dst_depot != -1 && (fleetCount() & 1) == 1;
	}

	function buildVehicle() {
		if (quote == null || src_depot == -1) return -1;
		if (slotsLeft() <= 0) return -1;
		local exec = AIExecMode();
		local far = buildAtFarEnd();
		local depot = far ? dst_depot : src_depot;
		local engine = quote.engine;
		local load = cargo;
		local vehicle = Act.buy(function():(depot, engine, load) {
			return AIVehicle.BuildVehicleWithRefit(depot, engine, load);
		}, AIEngine.GetPrice(engine));
		if (vehicle == -1) return -1;
		if (AIVehicle.GetCapacity(vehicle, cargo) <= 0) {
			AIVehicle.SellVehicle(vehicle);
			return -1;
		}
		AIGroup.MoveVehicle(group, vehicle);
		local mate = -1;
		foreach (other, _ in AIVehicleList_Group(group)) {
			if (other != vehicle && AIOrder.GetOrderCount(other) >= 2) {
				mate = other;
				break;
			}
		}
		local ordered = (mate != -1 && AIOrder.ShareOrders(vehicle, mate)) || writeOrders(vehicle);
		if (!ordered) {
			AIVehicle.SellVehicle(vehicle);
			return -1;
		}
		if (far) startAtFarEnd(vehicle);
		AIVehicle.StartStopVehicle(vehicle);
		return vehicle;
	}

	function cloneVehicle(model) {
		if (slotsLeft() <= 0) return -1;
		local exec = AIExecMode();
		local far = buildAtFarEnd();
		local depot = far ? dst_depot : src_depot;
		local vehicle = Act.buy(function():(depot, model) {
			return AIVehicle.CloneVehicle(depot, model, true);
		}, AIEngine.GetPrice(AIVehicle.GetEngineType(model)));
		if (vehicle == -1) {
			if (Act.last_error == AIVehicle.ERR_VEHICLE_NOT_AVAILABLE) design_date = 0;
			return -1;
		}
		if (AIOrder.GetOrderCount(vehicle) < 2) {
			AIVehicle.SellVehicle(vehicle);
			return -1;
		}
		if (far) startAtFarEnd(vehicle);
		AIVehicle.StartStopVehicle(vehicle);
		return vehicle;
	}

	/* First vehicles of a new or resumed line. */
	function launch() {
		if (quote == null) return false;
		fleet_cap = quote.fleet_max;
		local first = buildVehicle();
		if (first == -1) return false;
		if (mode != "water" && !isShuttle()) cloneVehicle(first);
		return true;
	}

	/* ---- looking after the line ---- */

	function waitingAtSource() {
		local waiting = AIStation.GetCargoWaiting(src_station, cargo);
		if (two_way && full_load_dst) {
			local far = AIStation.GetCargoWaiting(dst_station, cargo);
			if (far < waiting) waiting = far;
		}
		return waiting;
	}

	function sellParkedCounting() {
		local year = AIDate.GetYear(AIDate.GetCurrentDate());
		if (year != sold_year) {
			sold_year = year;
			sold_profit = 0;
		}
		foreach (vehicle, _ in AIVehicleList_Group(group)) {
			if (!AIVehicle.IsStoppedInDepot(vehicle)) continue;
			local profit = AIVehicle.GetProfitThisYear(vehicle);
			if (AIVehicle.SellVehicle(vehicle)) sold_profit += profit;
		}
	}

	/* Does the destination still take what we bring? */
	function destinationTakes() {
		if (feeds != -1) {
			local next = fedLine();
			return next != null && next.active() && !(next.saturated(cargo) && Lines.loadingAtStation(src_station, cargo).len() >= 2);
		}
		local accepting = AICargoList_StationAccepting(dst_station);
		if (accepting.HasItem(cargo)) return true;
		return Lines.loadingAtStation(dst_station, cargo).len() > (two_way ? 1 : 0);
	}

	function checkHealth() {
		if (!AIStation.IsValidStation(src_station) || !AIStation.IsValidStation(dst_station)) {
			retire("(station gone)");
			return;
		}
		if (feeds != -1 && fedLine() == null) {
			retire("(nothing to feed)");
			return;
		}
		local takes = destinationTakes();
		if (takes) {
			refusals = 0;
			if (state == Line.PAUSED) reopen();
			return;
		}
		if (state != Line.OPEN) return;
		/* Towns come and go as acceptors: give them a couple of months before giving up. */
		refusals++;
		if (dst_key != null && Atlas.node(dst_key).isTown() && refusals < 8) return;
		pause();
	}

	function freshenDesign() {
		local stale = quote == null || AIDate.GetCurrentDate() - design_date > 1500 || !AIEngine.IsBuildable(quote.engine);
		if (!stale) return;
		local better = redesign();
		design_date = AIDate.GetCurrentDate();
		if (better == null) return;
		quote = better;
		touch();
		/* Swap the fleet over a third at a time so the station is never left bare. */
		local old = [];
		foreach (vehicle, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.GetEngineType(vehicle) != quote.engine) old.append(vehicle);
		}
		local batch = old.len() / 3 + 1;
		for (local i = 0; i < batch && i < old.len(); i++) recall(old[i]);
		if (old.len() > batch) design_date = AIDate.GetCurrentDate() - 1500 + 60;
	}

	/* In autumn, withdraw vehicles that have lost money for two years running. */
	function cullLosers() {
		if (isFeeder() || isShuttle()) return;
		local month = AIDate.GetMonth(AIDate.GetCurrentDate());
		if (month < 10) return;
		foreach (vehicle, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.GetAge(vehicle) < 800) continue;
			if (AIVehicle.GetProfitLastYear(vehicle) + AIVehicle.GetProfitThisYear(vehicle) >= 0) continue;
			recall(vehicle);
			if (mode == "road" && fleet_cap > 1) fleet_cap--;
		}
	}

	function networkChanged() {
		touch();
		design_date = 0;
	}

	function tend() {
		if (building) return;
		pass++;
		if (state == Line.ENDING) {
			finishRetiring();
			return;
		}
		if (state == Line.GONE) return;
		sellParkedCounting();
		checkHealth();
		if (state != Line.OPEN) {
			if (state == Line.PAUSED) recallAll();
			return;
		}
		if (waiting_for_supply) {
			if (sourceSupply(cargo) <= 0) return;
			waiting_for_supply = false;
		}
		freshenDesign();
		if (quote == null) {
			retire("(no usable vehicle)");
			return;
		}
		local tight = slotsLeft() < 50;
		if (pass % 4 == 0) {
			trimIdle(tight);
			cullLosers();
		}
		if (fleet_cap <= 0) {
			retire("(no vehicle pays)");
			return;
		}
		if (slotsLeft() <= 0) return;

		if (pass % 6 == 0 && fleet_cap < quote.fleet_max) {
			local grow = isFeeder() ? wantsMore(cargo) : saturated(cargo);
			if (grow) fleet_cap = Util.lesser(quote.fleet_max, fleet_cap + Util.greater(1, quote.fleet_max / 12));
		}

		local running = fleetCount();
		if (running >= fleet_cap) return;
		local waiting = waitingAtSource();
		local threshold = running < 10 && !tight ? (Econ.goal == Econ.GOAL_CAPITAL ? 30 : 10) : 100;
		if (isShuttle() && threshold < 100) threshold = 100;
		if (running > 0 && waiting <= threshold) return;
		if (running == 0 && isFeeder() && !wantsMore(cargo)) return;
		if (jammed()) return;

		local model = template();
		if (model == -1) {
			launch();
			return;
		}
		local unit = AIVehicle.GetCapacity(model, cargo);
		if (unit <= 0) return;
		local reserve = 0;
		if (isShuttle()) reserve = unit * (running + 3);
		else if (Cargos.isTownMade(cargo)) reserve = Util.lesser(50, unit);
		local count = (waiting - reserve) / unit;
		local rating = AIStation.HasCargoRating(src_station, cargo) ? AIStation.GetCargoRating(src_station, cargo) : 100;
		if (waiting > 200 && unit > 200 && rating <= 25 && count < 1) count = 1;
		if (waiting > unit / 4 && mode != "road" && rating < 50 && count < 1) count = 1;
		if (isShuttle()) count = Util.lesser(1, count);
		else count = Util.lesser(4, count);
		count = Util.lesser(fleet_cap - running, count);
		if (count < 1) return;
		local price = AIEngine.GetPrice(quote.engine);
		if (price > 0) count = Util.clamp(Bank.reach() / price, 1, count);
		for (local i = 0; i < count; i++) {
			if (cloneVehicle(model) == -1) break;
		}
	}

	/*
	 * Once a year (in the last quarter): note the result, and give up on a line
	 * that has not paid over three years.
	 */
	function yearEnd() {
		local today = AIDate.GetCurrentDate();
		local year = AIDate.GetYear(today);
		if (AIDate.GetMonth(today) < 10 || reviewed_year == year || state != Line.OPEN) return;
		reviewed_year = year;
		if (today - born < 300) return;
		local upkeep = quote != null ? quote.upkeep : 0;
		results.append(AIGroup.GetProfitLastYear(group) - upkeep);
		if (results.len() > 5) results.remove(0);
		if (isFeeder() || isShuttle()) return;
		if (results.len() >= 3) {
			local total = 0;
			for (local i = results.len() - 3; i < results.len(); i++) total += results[i];
			if (total <= 0) retire("(three poor years)");
		}
	}

	function packFleet() {
		local data = packBase();
		data.src_depot <- src_depot;
		data.dst_depot <- dst_depot;
		data.visit_depots <- visit_depots;
		data.service_stops <- service_stops;
		data.full_load_dst <- full_load_dst;
		data.results <- results;
		data.reviewed_year <- reviewed_year;
		data.design_date <- design_date;
		data.waiting_for_supply <- waiting_for_supply;
		return data;
	}

	function unpackFleet(data) {
		unpackBase(data);
		src_depot = data.src_depot;
		dst_depot = data.dst_depot;
		visit_depots = data.visit_depots;
		service_stops = data.service_stops;
		full_load_dst = data.full_load_dst;
		results = data.results;
		reviewed_year = data.reviewed_year;
		design_date = data.design_date;
		waiting_for_supply = data.waiting_for_supply;
	}

	function pack() {
		return packFleet();
	}
}
