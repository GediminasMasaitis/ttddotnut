/*
 * ttddotnut - kernel/bank.nut
 * Money. The policy: keep the loan as small as the next bill allows.
 *   - Bank.settle() pays the loan down, leaving a small cash float.
 *   - Bank.raise(amount) borrows just enough to have `amount` in cash.
 * "Reach" is what the company could spend right now: cash plus unused credit.
 *
 * Duty - a hook for periodic company upkeep. Long computations and waits call
 * Duty.pulse() often; the registered job decides whether anything is due.
 */

Duty <- {
	job = null,          /* function() doing the periodic work */
	busy = false,

	function pulse() {
		if (busy || job == null) return;
		busy = true;
		try {
			job();
		} catch (problem) {
			busy = false;
			throw problem;
		}
		busy = false;
	}
}

Bank <- {
	FLOAT = 10000,       /* cash kept when repaying */
	scale = 1.0,         /* price level against the start of the game (inflation) */
	me = null,
	year_net = 0,        /* yearNet() as worked out on year_net_date */
	year_net_date = -1,

	function setup() {
		me = AICompany.ResolveCompanyID(AICompany.COMPANY_SELF);
		refresh();
	}

	function refresh() {
		local base = Rules.read("difficulty.max_loan", 300000);
		local now = AICompany.GetMaxLoanAmount();
		scale = (base > 0 && now > 0) ? now.tofloat() / base : 1.0;
		if (scale < 1.0) scale = 1.0;
	}

	/* An amount of start-of-game money at today's prices. */
	function priced(amount) {
		if (scale == 1.0) return amount;
		return (amount * scale).tointeger();
	}

	function cash() {
		local balance = AICompany.GetBankBalance(me);
		return balance > 1000000000 ? 1000000000 : balance;
	}

	function loan() {
		return AICompany.GetLoanAmount();
	}

	function reach() {
		return cash() + AICompany.GetMaxLoanAmount() - AICompany.GetLoanAmount();
	}

	/* Operating result (income + expenses) of a finished quarter; 1 = the latest. */
	function quarterNet(quarter = 1) {
		return AICompany.GetQuarterlyIncome(me, quarter) + AICompany.GetQuarterlyExpenses(me, quarter);
	}

	/*
	 * The result of the last four finished quarters. The game only moves those
	 * figures on when a month ends, so one reading a day is enough; route
	 * appraisal asks many thousands of times in a survey.
	 */
	function yearNet() {
		local today = AIDate.GetCurrentDate();
		if (today == year_net_date) return year_net;
		local total = 0;
		for (local q = 1; q <= 4; q++) total += quarterNet(q);
		year_net = total;
		year_net_date = today;
		return total;
	}

	/* Does the company earn at least `amount` (start-of-game money) a quarter? */
	function earns(amount) {
		return quarterNet(1) >= priced(amount);
	}

	/* Out of reach now and for the coming year. */
	function beyondMeans(cost) {
		return reach() < cost && yearNet() < cost;
	}

	/* Pay the loan down as far as the cash float allows (also borrows when cash is short). */
	function settle() {
		local balance = AICompany.GetBankBalance(me);
		local owed = AICompany.GetLoanAmount();
		local target = owed - balance + priced(FLOAT);
		if (target < 0) target = 0;
		local top = AICompany.GetMaxLoanAmount();
		if (target > top) target = top;
		if (target == owed) return;
		AICompany.SetMinimumLoanAmount(target);
	}

	/* Borrow so that `amount` is in the bank; false when credit does not stretch. */
	function raise(amount) {
		local balance = AICompany.GetBankBalance(me);
		if (balance >= amount) return true;
		local wanted = AICompany.GetLoanAmount() + (amount - balance);
		local top = AICompany.GetMaxLoanAmount();
		if (wanted > top) {
			AICompany.SetLoanAmount(top);
			return AICompany.GetBankBalance(me) >= amount;
		}
		AICompany.SetMinimumLoanAmount(wanted);
		return AICompany.GetBankBalance(me) >= amount;
	}

	/*
	 * Wait until `amount` can be paid, borrowing as needed. Company upkeep keeps
	 * running meanwhile. Gives up after `max_days` (0 = 400 days) and answers false.
	 */
	function await(amount, max_days = 0) {
		if (raise(amount)) return true;
		local deadline = AIDate.GetCurrentDate() + (max_days > 0 ? max_days : 400);
		while (AIDate.GetCurrentDate() < deadline) {
			Duty.pulse();
			if (raise(amount)) return true;
			AIController.Sleep(37);
		}
		return raise(amount);
	}
}
