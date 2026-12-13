/*
 * ttddotnut - ops/director.nut
 * Runs the company: decides what is scarce (the goal), has the planner survey
 * the map, builds plans best first while pacing the spending, and keeps the
 * existing lines looked after through the periodic upkeep pass.
 */

Director <- {
	upkeep_due = 0,
	year_done = 0,
	loan_before = null,     /* loan when the previous round started */
	dirty = null,           /* "node:cargo" touched by a build in this round */
	built_lines = 0,
	walk = null,            /* this round's survey, while it still has sources to look at */
	/*
	 * A company without lines starts building once its survey has run this
	 * many days; the rest of the survey is done while the first lines fill up.
	 * In 24 opening surveys the three best plans were all known by day 18,
	 * and the surveys went on to day 25 on average.
	 */
	OPENING_DAYS = 18,

	function setup() {
		dirty = {};
	}

	/* ---- the goal ---- */

	function rich() {
		local reach = Bank.reach();
		if (reach > Bank.priced(10000000)) return true;
		local comfortable = (reach > Bank.priced(500000) && Bank.earns(100000)) || reach > Bank.priced(2000000);
		if (!comfortable) return false;
		local owed = Bank.loan();
		return owed == 0 || (loan_before != null && owed < loan_before);
	}

	function chooseGoal() {
		local goal = Econ.GOAL_CAPITAL;
		if (!Rules.inflation && rich() && Modes.plentyOfSlots()) goal = Econ.GOAL_PACE;
		if (goal != Econ.goal) Log.info("goal is now " + (goal == Econ.GOAL_PACE ? "pace (income per building day)" : "capital (return on investment)"));
		Econ.goal = goal;
	}

	/* ---- periodic upkeep; registered as the Duty job ---- */

	function upkeep() {
		local today = AIDate.GetCurrentDate();
		if (today < upkeep_due) return;
		local exec = AIExecMode();
		local rail_type = AIRail.GetCurrentRailType();
		local road_type = AIRoad.GetCurrentRoadType();
		local indent = Log.indent_text;
		Log.indent_text = "";

		Rules.refresh();
		Bank.refresh();
		Bank.settle();
		Atlas.monthly();
		handleEvents();

		foreach (line in Util.valuesOf(Lines.all)) {
			if (line.mode == "rail") line.tend();
		}
		foreach (line in Util.valuesOf(Lines.all)) {
			if (line.mode != "rail") line.tend();
		}
		yearEnd();
		statues();
		Bank.settle();

		local took = AIDate.GetCurrentDate() - today;
		local pause = 7;
		if (took > 7) {
			local can_grow = false;
			foreach (mode in Modes.list) {
				if (Modes.enabled(mode) && !Modes.crowded(mode)) can_grow = true;
			}
			if (can_grow) pause = Util.lesser(30, took);
			Log.debug("upkeep took " + took + " days");
		}
		upkeep_due = AIDate.GetCurrentDate() + pause;

		Log.indent_text = indent;
		if (AIRail.IsRailTypeAvailable(rail_type)) AIRail.SetCurrentRailType(rail_type);
		if (AIRoad.IsRoadTypeAvailable(road_type)) AIRoad.SetCurrentRoadType(road_type);
	}

	function handleEvents() {
		while (AIEventController.IsEventWaiting()) {
			local event = AIEventController.GetNextEvent();
			switch (event.GetEventType()) {
				case AIEvent.ET_INDUSTRY_CLOSE: {
					local id = AIEventIndustryClose.Convert(event).GetIndustryID();
					Atlas.industryClosed(id);
					Lines.nodeClosed("I" + id);
					break;
				}
				case AIEvent.ET_INDUSTRY_OPEN:
					Atlas.industryOpened(AIEventIndustryOpen.Convert(event).GetIndustryID());
					break;
				case AIEvent.ET_VEHICLE_LOST: {
					local vehicle = AIEventVehicleLost.Convert(event).GetVehicleID();
					if (AIVehicle.IsValidVehicle(vehicle)) {
						local line = Lines.ofVehicle(vehicle);
						if (line != null) line.vehicleLost(vehicle);
					}
					break;
				}
				case AIEvent.ET_ENGINE_PREVIEW:
					AIEventEnginePreview.Convert(event).AcceptPreview();
					break;
				case AIEvent.ET_ENGINE_AVAILABLE:
					Planner.refreshSurface(true);
					break;
			}
		}
	}

	/* Once a year, in the last quarter: each line and each mode looks at its books. */
	function yearEnd() {
		local today = AIDate.GetCurrentDate();
		if (AIDate.GetMonth(today) < 10 || AIDate.GetYear(today) == year_done) return;
		year_done = AIDate.GetYear(today);
		foreach (line in Util.valuesOf(Lines.all)) {
			if ("yearEnd" in line) line.yearEnd();
		}
		foreach (mode in Modes.list) {
			if ("yearly" in mode) mode.yearly();
		}
	}

	/* A statue lifts every station rating in its town; worth it once cash sits idle. */
	function statues() {
		if (Bank.cash() <= Bank.priced(400000) || Bank.yearNet() < Bank.priced(300000)) return;
		foreach (line in Lines.all) {
			if (!line.active() || line.isShuttle()) continue;
			if (line.mode != "rail" && !line.wantsMore(line.cargo)) continue;
			/* A statue lifts the ratings by a tenth; the line must be big enough for that to pay. */
			if (line.quote == null || line.quote.income < Bank.priced(500000)) continue;
			local town = AITile.GetClosestTown(AIBaseStation.GetLocation(line.src_station));
			if (!AITown.IsValidTown(town) || AITown.HasStatue(town)) continue;
			if (!AITown.IsActionAvailable(town, AITown.TOWN_ACTION_BUILD_STATUE)) continue;
			AITown.PerformTownAction(town, AITown.TOWN_ACTION_BUILD_STATUE);
			if (Bank.cash() <= Bank.priced(400000)) return;
		}
	}

	/* Let game days pass while the lines are kept looked after. */
	function idle(days) {
		local until = AIDate.GetCurrentDate() + days;
		while (AIDate.GetCurrentDate() < until) {
			Duty.pulse();
			/* Waiting is the time to think: a survey that was left unfinished goes on here. */
			if (walk != null) surveyOn();
			else AIController.Sleep(30);
		}
	}

	/* Let the unfinished survey look at one more source. Planning is done in test mode. */
	function surveyOn() {
		local test = AITestMode();
		local found = resume walk;
		if (found == null || found >= 400) walk = null;
	}

	/* ---- building ---- */

	function endKey(plan) {
		return plan.dst != null ? plan.dst.key : "S" + plan.station;
	}

	/* Is a plan still worth starting? */
	function gate(plan) {
		local mode = Modes.byKey(plan.mode);
		local q = plan.quote;
		if (mode == null) return false;
		if ((plan.src.key + ":" + plan.cargo) in dirty) return false;
		if (plan.two_way && (plan.dst.key + ":" + plan.cargo) in dirty) return false;
		if (!plan.src.alive() || (plan.dst != null && !plan.dst.alive())) return false;
		if (!plan.src.open(plan.cargo, plan.mode)) return false;
		if (plan.two_way && !plan.dst.open(plan.cargo, plan.mode)) return false;
		if (Atlas.siteBanned(plan.src.key, plan.cargo, plan.mode)) return false;
		if (plan.dst != null && Atlas.siteBanned(plan.dst.key, plan.cargo, plan.mode)) return false;
		if (Atlas.pairBanned(plan.src.key, endKey(plan), plan.mode)) return false;
		if (plan.kind == "line") {
			if (!Modes.roomForLine(mode)) return false;
		} else if (!Modes.roomForFeeder(mode)) {
			return false;
		}
		if (plan.kind == "feeder") {
			local trunk = Lines.get(plan.into);
			if (trunk == null || !trunk.active() || !AIStation.IsValidStation(plan.station)) return false;
			if (built_lines > 1 && trunk.saturated(plan.cargo)) return false;
		}
		if (plan.dst != null && !plan.two_way && !plan.dst.takes(plan.cargo)) return false;
		if (q.value < 0) return false;
		/* While money is the limit, do not start what it cannot carry. */
		if (Econ.goal == Econ.GOAL_CAPITAL && q.build_cost + q.price > Bank.reach() + Util.greater(0, Bank.quarterNet())) return false;
		return true;
	}

	function noteFailure(plan) {
		local reason = plan.failure == null ? "other" : plan.failure;
		Log.info("failed (" + reason + "): " + Planner.describe(plan));
		local short = Act.refusedByTown();
		if (reason == "site_src") {
			Atlas.banSite(plan.src.key, plan.cargo, plan.mode, short ? 60 : 700);
		} else if (reason == "site_dst") {
			if (plan.dst != null) Atlas.banSite(plan.dst.key, plan.cargo, plan.mode, short ? 60 : 700);
			else Atlas.banPair(plan.src.key, endKey(plan), plan.mode, 700);
		} else if (reason == "path") {
			Atlas.banPair(plan.src.key, endKey(plan), plan.mode, 1100);
		} else if (reason != "money") {
			Atlas.banPair(plan.src.key, endKey(plan), plan.mode, short ? 60 : 365);
		}
	}

	function noteSuccess(plan, line) {
		built_lines++;
		Log.info("built " + line.label());
		foreach (cargo in line.cargos) {
			dirty[plan.src.key + ":" + cargo] <- true;
			if (plan.two_way) dirty[plan.dst.key + ":" + cargo] <- true;
		}
		if (plan.kind == "feeder") {
			local trunk = Lines.get(plan.into);
			if (trunk != null) trunk.networkChanged();
		}
		foreach (other in Lines.loadingAtStation(line.dst_station, line.cargo)) {
			if (other != line) other.networkChanged();
		}
		Lines.touchAll();
	}

	/* Build one plan. Returns the line or null. */
	function construct(plan) {
		Log.enter("building " + Planner.describe(plan));
		local exec = AIExecMode();
		local line = Modes.byKey(plan.mode).build(plan);
		Log.resetIndent();
		if (line == null) noteFailure(plan);
		else noteSuccess(plan, line);
		return line;
	}

	/*
	 * Work through the queue, best plan first, until `deadline`. While capital
	 * is the limit the next project only starts once the lines already built
	 * can still be given the vehicles they were planned with.
	 */
	function buildPhase(deadline, search_days) {
		local started = AIDate.GetCurrentDate();
		local reserve = 0;
		local settle_date = started;
		local successes = 0;
		while (true) {
			/* Out of plans while the survey has more to look at: let it look. */
			while (Planner.peek() == null && walk != null) {
				surveyOn();
				Duty.pulse();
			}
			if (Planner.peek() == null) break;
			local plan = Planner.pop();
			if (plan.mode != "air") Duty.pulse();
			if (!gate(plan)) continue;
			local line = construct(plan);
			if (AIDate.GetCurrentDate() > deadline) break;
			if (line == null) continue;
			successes++;
			if (AIDate.GetCurrentDate() <= deadline) Planner.followUps(line);

			local next = Planner.peek();
			if (next == null || Econ.goal != Econ.GOAL_CAPITAL) continue;
			if (rich() && AIDate.GetCurrentDate() - started > search_days) break;
			local q = plan.quote;
			local missing = q.fleet - line.fleetCount();
			if (missing > 0) reserve += q.price * missing;
			local next_cost = next.quote.build_cost + next.quote.price;
			local per_quarter = Bank.quarterNet();
			local trip = ("trip_days" in q) ? q.trip_days : 2 * (q.cruise_days + q.load_days);
			local needs = reserve + next_cost - per_quarter * (AIDate.GetCurrentDate() - started) / 90;
			local means = Bank.reach() + per_quarter * trip / 90;
			settle_date = Util.greater(settle_date, AIDate.GetCurrentDate() + trip);
			if (means < needs) {
				local wait = Util.lesser(180, Util.lesser(deadline - AIDate.GetCurrentDate(), Util.greater(0, settle_date - AIDate.GetCurrentDate())));
				if (wait >= 180) break;
				Log.info("pausing " + wait + " days for the last lines to fill up");
				idle(wait);
				local rounds = 0;
				local short = false;
				while (Bank.reach() < next_cost) {
					if (++rounds > 18 || AIDate.GetCurrentDate() > deadline) {
						short = true;
						break;
					}
					idle(10);
				}
				if (short) break;
			}
			if (next.quote.value < 200) break;
		}
		return successes;
	}

	/*
	 * Fill the queue: new lines from the survey, then what would help the lines
	 * already running. Planning is done in test mode so nothing gets built.
	 */
	function gather(patience) {
		local test = AITestMode();
		local started = AIDate.GetCurrentDate();
		local opening = Lines.all.len() == 0;
		walk = Planner.survey();
		while (true) {
			local found = resume walk;
			if (found == null) {
				walk = null;
				break;
			}
			Duty.pulse();
			local spent = AIDate.GetCurrentDate() - started;
			if (found >= 400 || (spent > patience && found > 0 && Bank.reach() > Bank.priced(100000))) {
				walk = null;
				break;
			}
			/* The opening: build with what is known and keep the survey for later (see idle()). */
			if (opening && found > 0 && spent >= OPENING_DAYS) break;
		}
		local limit = AIDate.GetCurrentDate() + 90;
		foreach (line in Util.valuesOf(Lines.all)) {
			if (AIDate.GetCurrentDate() > limit) break;
			if (!line.active() || line.isShuttle()) continue;
			foreach (plan in Planner.feedersFor(line)) Planner.push(plan);
			foreach (plan in Planner.suppliesFor(line)) Planner.push(plan);
			Duty.pulse();
		}
	}

	/* One round: survey, then build. Returns the number of lines built. */
	function round() {
		Rules.refresh();
		Bank.refresh();
		chooseGoal();
		loan_before = Bank.loan();
		Planner.clear();
		Planner.refreshSurface();
		dirty = {};
		Duty.pulse();

		local started = AIDate.GetCurrentDate();
		Log.enter("survey");
		gather(Lines.all.len() == 0 ? 30 : 150);
		local search_days = AIDate.GetCurrentDate() - started;
		Log.leave("survey done: " + Planner.queue.len() + " plans in " + search_days + " days");
		local best = Planner.peek();
		if (best != null) Log.info("best: " + Planner.describe(best));

		local deadline = AIDate.GetCurrentDate() + Util.greater(365, 2 * search_days);
		local built = buildPhase(deadline, search_days);
		walk = null;
		Planner.clear();
		return built;
	}

	function run() {
		while (true) {
			local built = round();
			if (built == 0) idle(Lines.all.len() == 0 ? 20 : 45);
			else idle(1);
		}
	}

	function pack() {
		return { year_done = year_done, built_lines = built_lines };
	}

	function unpack(data) {
		if (data == null) return;
		year_done = data.year_done;
		built_lines = data.built_lines;
	}
}
