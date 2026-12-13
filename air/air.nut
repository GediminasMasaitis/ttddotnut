/*
 * ttddotnut - air/air.nut
 * Entry file of the air mode. The mode registers itself here.
 */

require("airports.nut");
require("air_model.nut");
require("air_line.nut");
require("air_builder.nut");

AirMode <- {
	key = "air",
	vehicle_type = AIVehicle.VT_AIR,
	new_line_share = 95,
	root = null,           /* the root table, to see which optional modules are there */

	/* Is a module of that name part of this build? */
	function loaded(name) {
		return name in root;
	}

	function setup() {
		Airports.setup();
		AirModel.setup();
	}

	function quote(cargo, distance, supply, two_way, hints) {
		return AirModel.quote(cargo, distance, supply, two_way, hints);
	}

	function resize(q) {
		return AirModel.resize(q);
	}

	function suits(q, from_tile, to_tile) {
		return AirModel.suits(q, from_tile, to_tile);
	}

	function build(plan) {
		return AirBuilder.build(plan);
	}

	function restore(data) {
		local line = AirLine();
		line.unpack(data);
		return line;
	}

	/*
	 * When aircraft slots run short, the lines earning least per aircraft make
	 * room: about one in thirty, judged over the years on record.
	 */
	function pruneWeakest() {
		if (!Modes.crowded(this)) return;
		local rated = [];
		foreach (line in Lines.ofMode(key)) {
			if (!line.active() || line.results.len() < 2) continue;
			local planes = Util.greater(1, line.fleetCount());
			rated.append({ line = line, worth = Util.sumOf(line.results) / line.results.len() / planes });
		}
		if (rated.len() < 10) return;
		Util.sortAscending(rated, "worth");
		local count = Util.greater(1, rated.len() * 3 / 100);
		for (local i = 0; i < count; i++) rated[i].line.retire("(least rewarding use of aircraft)");
	}

	/* Once a year: a fresh look at the aircraft on offer, a tidy-up, and a line on each service for the log. */
	function yearly() {
		AirModel.forgetCatalog();
		Airports.sweep();
		pruneWeakest();
		foreach (line in Lines.ofMode(key)) {
			if (line.active()) Log.debug(line.label() + ": " + line.fleetCount() + " of " + line.fleet_cap
				+ " aircraft, last year " + Log.money(AIGroup.GetProfitLastYear(line.group)));
		}
	}

	function pack() {
		return { level_bans = Airports.level_bans.pack() };
	}

	function unpack(data) {
		if (data != null && "level_bans" in data) Airports.level_bans.unpack(data.level_bans);
	}
}

/* At file level `this` is the root table. */
AirMode.root = this;
Modes.register(AirMode);
