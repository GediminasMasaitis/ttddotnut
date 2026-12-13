/*
 * ttddotnut - transport/modes.nut
 * The registry of transport modes. Each mode (rail, road, air, water) is a
 * table registered here; the planner and director treat them all alike.
 *
 * A mode table provides:
 *   key            "rail" | "road" | "air" | "water"
 *   vehicle_type   AIVehicle.VT_*
 *   new_line_share share of the vehicle limit above which no new line is planned
 *   function quote(cargo, distance, supply, two_way, hints)
 *        The best design for carrying `supply` units a month over `distance`
 *        tiles, as a quote table (see economy/econ.nut) with Econ.score()
 *        applied, or null when nothing works. `hints` is a table that may hold
 *        { feeder = true } and mode-specific keys. This is the expensive call.
 *   function resize(quote)
 *        Re-derive fleet, waiting time and trip income after the planner
 *        changed quote.distance / pay_distance / supply / transit_extra /
 *        cascade (the engine choice stays), then Econ.score(quote).
 *   function suits(quote, from_tile, to_tile)
 *        Cheap check that this mode can physically link the two places; may
 *        scale quote.value down for bad terrain. False to drop the plan.
 *   function build(plan)
 *        Build the line for a plan (see economy/planner.nut). Returns the Line
 *        (already Lines.enroll()ed, with its first vehicles ordered) or null
 *        with plan.failure set to "site_src", "site_dst", "path", "money" or
 *        "other". Must clean up after itself on failure.
 *   function restore(data)
 *        Re-create a line from what its pack() returned.
 *   function yearly()         (optional) once-a-year mode-wide review
 *   function setup()          (optional) called once at start, after the core is up
 */

Modes <- {
	list = [],

	function register(mode) {
		list.append(mode);
	}

	function byKey(key) {
		foreach (mode in list) {
			if (mode.key == key) return mode;
		}
		return null;
	}

	/* The mode may run vehicles at all. */
	function enabled(mode) {
		return Rules.limit_of[mode.vehicle_type] > 0;
	}

	function crowded(mode) {
		local limit = Rules.limit_of[mode.vehicle_type];
		if (limit <= 0) return true;
		return Rules.slotsLeft(mode.vehicle_type) <= limit * (100 - mode.new_line_share) / 100;
	}

	/* Is there room for a whole new line of this mode? */
	function roomForLine(mode) {
		if (!enabled(mode)) return false;
		if (!crowded(mode)) return true;
		/* When every mode is crowded, the one with slots left still gets to build. */
		foreach (other in list) {
			if (other != mode && enabled(other) && !crowded(other)) return false;
		}
		return Rules.slotsLeft(mode.vehicle_type) > 30;
	}

	/* Feeders are let in a little longer than new main lines. */
	function roomForFeeder(mode) {
		if (!enabled(mode)) return false;
		local room = Rules.slotsLeft(mode.vehicle_type);
		if (room > 30) return true;
		return room > Rules.limit_of[mode.vehicle_type] / 10;
	}

	/* Is any mode far from its vehicle limit? Then build time, not slots, is what is scarce. */
	function plentyOfSlots() {
		foreach (mode in list) {
			local limit = Rules.limit_of[mode.vehicle_type];
			if (limit <= 0) continue;
			local used = Rules.fleetSize(mode.vehicle_type);
			if (limit - used >= 100 && used * 10 < limit * 7) return true;
		}
		return false;
	}
}
