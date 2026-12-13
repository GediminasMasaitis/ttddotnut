/*
 * ttddotnut - road/road.nut
 * Entry file of the road mode. The mode registers itself here.
 */

require("road_net.nut");
require("road_model.nut");
require("road_path.nut");
require("road_works.nut");
require("road_stop.nut");
require("town_reach.nut");
require("road_line.nut");
require("road_build.nut");
require("town_shuttle.nut");

RoadMode <- {
	key = "road",
	vehicle_type = AIVehicle.VT_ROAD,
	new_line_share = 80,
	SEA_RUN = 50,          /* most sea tiles in a row a road is expected to get around or across */

	function setup() {
		RoadNet.setup();
		RoadModel.setup();
		RoadPath.setup();
		TownShuttles.setup();
	}

	function quote(cargo, distance, supply, two_way, hints) {
		return RoadModel.quote(cargo, distance, supply, two_way, hints);
	}

	function resize(q) {
		return RoadModel.resize(q);
	}

	function suits(q, from_tile, to_tile) {
		return Land.joinable(from_tile, to_tile, SEA_RUN);
	}

	function build(plan) {
		return RoadBuild.build(plan);
	}

	function restore(data) {
		local line = data.shuttle ? ShuttleLine() : RoadLine();
		line.unpackRoad(data);
		return line;
	}

	function yearly() {
		RoadModel.forget();
		local before = RoadNet.select();
		TownShuttles.review();
		RoadNet.restore(before);
	}

	function pack() {
		return { net = RoadNet.pack(), shuttles = TownShuttles.pack() };
	}

	function unpack(data) {
		if (data == null) return;
		if ("net" in data) RoadNet.unpack(data.net);
		if ("shuttles" in data) TownShuttles.unpack(data.shuttles);
	}
}

Modes.register(RoadMode);
