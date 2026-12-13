/*
 * ttddotnut - kernel/log.nut
 * Leveled logging with a date stamp and indentation for nested work.
 */

Log <- {
	/* 0 = errors only, 1 = +warnings, 2 = +info, 3 = +debug */
	verbosity = 2,
	indent_text = "",

	function stamp() {
		local d = AIDate.GetCurrentDate();
		return AIDate.GetYear(d) + "." + AIDate.GetMonth(d) + "." + AIDate.GetDayOfMonth(d) + " ";
	}

	function error(text) {
		AILog.Error(stamp() + indent_text + text);
	}

	function warn(text) {
		if (verbosity >= 1) AILog.Warning(stamp() + indent_text + text);
	}

	function info(text) {
		if (verbosity >= 2) AILog.Info(stamp() + indent_text + text);
	}

	function debug(text) {
		if (verbosity >= 3) AILog.Info(stamp() + indent_text + text);
	}

	/* Open a nested section; every line until leave() is indented. */
	function enter(text) {
		info(text);
		indent_text += "  ";
	}

	function leave(text = null) {
		if (indent_text.len() >= 2) indent_text = indent_text.slice(2);
		if (text != null) info(text);
	}

	/* Drop any indentation left behind by an aborted section. */
	function resetIndent() {
		indent_text = "";
	}

	function tileText(tile) {
		return AIMap.GetTileX(tile) + ":" + AIMap.GetTileY(tile);
	}

	function money(amount) {
		if (amount >= 10000000 || amount <= -10000000) return (amount / 1000000) + "M";
		if (amount >= 10000 || amount <= -10000) return (amount / 1000) + "k";
		return amount.tostring();
	}
}
