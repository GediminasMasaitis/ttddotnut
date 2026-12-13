/*
 * ttddotnut - kernel/util.nut
 * Small generic helpers. Nothing in here knows about the game rules.
 */

Util <- {
	/* The built-in min()/max() only take integers; these take anything comparable. */
	function lesser(a, b) { return a < b ? a : b; }
	function greater(a, b) { return a > b ? a : b; }

	function clamp(value, low, high) {
		if (value < low) return low;
		if (value > high) return high;
		return value;
	}

	function sign(value) {
		if (value > 0) return 1;
		if (value < 0) return -1;
		return 0;
	}

	/* Integer division rounding up, for positive operands. */
	function ceilDiv(a, b) {
		return (a + b - 1) / b;
	}

	function roundToInt(value) {
		return (value + (value >= 0 ? 0.5 : -0.5)).tointeger();
	}

	/* Items of an AIList as an array, in the list's current order. */
	function itemsOf(ai_list) {
		local out = [];
		foreach (item, _ in ai_list) out.append(item);
		return out;
	}

	function keysOf(table) {
		local out = [];
		foreach (key, _ in table) out.append(key);
		return out;
	}

	function valuesOf(table) {
		local out = [];
		foreach (_, value in table) out.append(value);
		return out;
	}

	function contains(array, wanted) {
		foreach (item in array) {
			if (item == wanted) return true;
		}
		return false;
	}

	function removeItem(array, wanted) {
		foreach (index, item in array) {
			if (item == wanted) {
				array.remove(index);
				return true;
			}
		}
		return false;
	}

	function sumOf(array) {
		local total = 0;
		foreach (item in array) total += item;
		return total;
	}

	/* Sort an array of tables/instances by a numeric field, highest first. */
	function sortDescending(array, field) {
		array.sort(function(a, b):(field) {
			if (a[field] > b[field]) return -1;
			if (a[field] < b[field]) return 1;
			return 0;
		});
		return array;
	}

	function sortAscending(array, field) {
		array.sort(function(a, b):(field) {
			if (a[field] < b[field]) return -1;
			if (a[field] > b[field]) return 1;
			return 0;
		});
		return array;
	}

	/* Linear interpolation of y at x over ascending sample points xs/ys. */
	function interpolate(xs, ys, x) {
		local last = xs.len() - 1;
		if (x <= xs[0]) return ys[0];
		if (x >= xs[last]) return ys[last];
		for (local i = 1; i <= last; i++) {
			if (x <= xs[i]) {
				local span = xs[i] - xs[i - 1];
				if (span == 0) return ys[i];
				return ys[i - 1] + (ys[i] - ys[i - 1]) * (x - xs[i - 1]) / span;
			}
		}
		return ys[last];
	}

	function shallowCopy(table) {
		local out = {};
		foreach (key, value in table) out[key] <- value;
		return out;
	}

	function joinText(array, separator) {
		local out = "";
		foreach (index, item in array) {
			if (index > 0) out += separator;
			out += item;
		}
		return out;
	}
}

/*
 * A table whose entries are forgotten after a number of days.
 * Used for "do not try this again for a while" memory.
 */
class Memo {
	entries = null;

	constructor() {
		entries = {};
	}

	function remember(key, days, value = true) {
		entries[key] <- { until = AIDate.GetCurrentDate() + days, value = value };
	}

	function recall(key) {
		if (!(key in entries)) return null;
		local entry = entries[key];
		if (entry.until < AIDate.GetCurrentDate()) {
			delete entries[key];
			return null;
		}
		return entry.value;
	}

	function has(key) {
		return recall(key) != null;
	}

	function forget(key) {
		if (key in entries) delete entries[key];
	}

	function prune() {
		local today = AIDate.GetCurrentDate();
		local dead = [];
		foreach (key, entry in entries) {
			if (entry.until < today) dead.append(key);
		}
		foreach (key in dead) delete entries[key];
	}

	function pack() {
		prune();
		local out = [];
		foreach (key, entry in entries) out.append([key, entry.until, entry.value]);
		return out;
	}

	function unpack(data) {
		entries = {};
		if (data == null) return;
		foreach (row in data) entries[row[0]] <- { until = row[1], value = row[2] };
	}
}
