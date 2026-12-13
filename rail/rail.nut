/*
 * ttddotnut - rail/rail.nut
 * Entry file of the rail mode. The mode registers itself here.
 *
 *   stock.nut        which locomotives and wagons exist and what is known about them
 *   train_model.nut  train physics and the appraisal of a rail line
 *   yard.nut         stations: layouts and where to put them
 *   track*.nut       finding and laying the track between two yards
 *   rail_line.nut    a line in service: its trains, its upkeep, its end
 *   rail_build.nut   building a line for a plan
 */

require("stock.nut");
require("train_model.nut");
require("yard.nut");
require("track.nut");
require("track_search.nut");
require("track_works.nut");
require("rail_line.nut");
require("rail_build.nut");

Rail <- {
	key = "rail",
	vehicle_type = AIVehicle.VT_RAIL,
	new_line_share = 90,
	multi_cargo = true,
	globals = this,        /* the root table, to see which optional modules are loaded */
	walls = null,          /* Memo: pairs of map squares no track could be laid between */

	function has(name) {
		return name in globals;
	}

	function setup() {
		Stock.setup();
		TrainModel.setup();
		Yards.setup();
		walls = Memo();
	}

	/* The two map squares (32 tiles a side) a link runs between, as a key. */
	function wallKey(from_tile, to_tile) {
		local a = (from_tile / Grid.width / 32) * 256 + (from_tile % Grid.width) / 32;
		local b = (to_tile / Grid.width / 32) * 256 + (to_tile % Grid.width) / 32;
		return a < b ? a + ":" + b : b + ":" + a;
	}

	/*
	 * A track search between the two places came to a halt far from its goal:
	 * something lies across the way (often our own lines, bundled too closely
	 * to bridge). Other links between the same squares would fare no better.
	 */
	function noteWall(from_tile, to_tile) {
		walls.remember(wallKey(from_tile, to_tile), 900);
	}

	function quote(cargo, distance, supply, two_way, hints) {
		if (AIRailTypeList().IsEmpty()) return null;
		return TrainModel.best(cargo, distance, supply, two_way, hints);
	}

	function resize(q) {
		return TrainModel.reprice(q);
	}

	/*
	 * Rails cross short stretches of water on bridges but not the open sea, and
	 * a locomotive short of power loses its edge where the land rises steeply.
	 */
	function suits(q, from_tile, to_tile) {
		if (!Land.joinable(from_tile, to_tile, 8)) return false;
		if (walls.has(wallKey(from_tile, to_tile))) return false;
		local rise = Util.greater(Land.climb(from_tile, to_tile), Land.climb(to_tile, from_tile));
		if (rise <= 4 || q.value <= 0) return true;
		local consist = q.design;
		if (consist.pull < Rules.train_slope * 50000) q.value = q.value * 8 / (4 + rise);
		else if (consist.power < Rules.train_slope * 600) q.value = q.value * 16 / (12 + rise);
		return true;
	}

	function build(plan) {
		local line = RailBuild.build(plan);
		if (line == null && plan.failure == null) plan.failure = "other";
		return line;
	}

	function restore(data) {
		return RailLine.unpack(data);
	}

	/* New models come out and old ones are withdrawn: read the catalogue afresh. */
	function yearly() {
		Stock.flush();
	}

	function pack() {
		return {
			stock = Stock.pack(), spoiled = Yards.pack(), walls = walls.pack(),
			cost_scale = TrainModel.cost_scale, town_share = TrainModel.town_share
		};
	}

	function unpack(data) {
		if (data == null) return;
		Stock.unpack(data.stock);
		Yards.unpack(data.spoiled);
		if ("walls" in data) walls.unpack(data.walls);
		TrainModel.cost_scale = data.cost_scale;
		TrainModel.town_share = data.town_share;
	}
}

Modes.register(Rail);
