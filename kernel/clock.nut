/*
 * ttddotnut - kernel/clock.nut
 * Calendar helpers. Dates are the game's day counters.
 */

Clock <- {
	TICKS_PER_DAY = 74,
	DAYS_PER_YEAR = 365,

	function today() {
		return AIDate.GetCurrentDate();
	}

	function year() {
		return AIDate.GetYear(AIDate.GetCurrentDate());
	}

	function month() {
		return AIDate.GetMonth(AIDate.GetCurrentDate());
	}

	function daysSince(date) {
		return AIDate.GetCurrentDate() - date;
	}

	/* First day of the current calendar year. */
	function yearStart() {
		return AIDate.GetDate(year(), 1, 1);
	}

	function dateText(date) {
		return AIDate.GetYear(date) + "-" + AIDate.GetMonth(date) + "-" + AIDate.GetDayOfMonth(date);
	}

	/*
	 * Let the game run for a number of days. Scripts are not woken every game
	 * tick (the competitor speed setting decides how often), so the calendar is
	 * watched rather than ticks counted.
	 */
	function idleDays(days) {
		local until = AIDate.GetCurrentDate() + days;
		while (AIDate.GetCurrentDate() < until) AIController.Sleep(5);
	}
}

/*
 * Something that becomes due every `period` days.
 * due() answers true once per period and re-arms itself.
 */
class Timer {
	period = 0;
	next_date = 0;

	constructor(period_days, first_delay = 0) {
		period = period_days;
		next_date = AIDate.GetCurrentDate() + first_delay;
	}

	function due() {
		local today = AIDate.GetCurrentDate();
		if (today < next_date) return false;
		next_date = today + period;
		return true;
	}

	function postpone(days) {
		next_date = AIDate.GetCurrentDate() + days;
	}
}
