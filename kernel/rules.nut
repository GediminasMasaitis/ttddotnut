/*
 * ttddotnut - kernel/rules.nut
 * A snapshot of the game settings and of this AI's own settings.
 * Call Rules.refresh() now and then; settings can change in a running game.
 */

Rules <- {
	/* game settings */
	station_spread = 12,
	max_train_tiles = 7,
	distant_join = true,
	breakdowns = 0,              /* 0 none, 1 reduced, 2 normal */
	inflation = false,
	infra_upkeep = false,        /* infrastructure maintenance */
	freight_weight = 1,          /* freight train weight multiplier */
	train_slope = 3,             /* slope steepness for trains, percent */
	road_slope = 7,
	forbid_90 = false,           /* trains may not take 90 degree turns */
	quadratic_towns = true,      /* town cargo grows with population squared */
	airport_noise = false,
	max_bridge = 64,
	max_tunnel = 64,
	stop_on_town_road = true,
	stop_on_rival_road = true,
	limit_of = null,             /* vehicle type -> max vehicles (0 when the type is off) */

	/* AI settings */
	cargo_scope = 0,             /* 0 all, 1 passengers and mail, 2 freight */
	keep_water = true,

	function read(name, fallback) {
		if (!AIGameSettings.IsValid(name)) return fallback;
		return AIGameSettings.GetValue(name);
	}

	function refresh() {
		station_spread = read("station.station_spread", 12);
		if (station_spread < 4) station_spread = 12;
		max_train_tiles = read("vehicle.max_train_length", 7);
		distant_join = read("station.distant_join_stations", 1) != 0;
		breakdowns = read("difficulty.vehicle_breakdowns", 0);
		inflation = read("economy.inflation", 0) != 0;
		infra_upkeep = read("economy.infrastructure_maintenance", 0) != 0;
		freight_weight = read("vehicle.freight_trains", 1);
		train_slope = read("vehicle.train_slope_steepness", 3);
		road_slope = read("vehicle.roadveh_slope_steepness", 7);
		forbid_90 = read("pf.forbid_90_deg", 0) != 0;
		quadratic_towns = read("economy.town_cargogen_mode", 0) == 0;
		airport_noise = read("economy.station_noise_level", 0) != 0;
		max_bridge = read("construction.max_bridge_length", 64);
		max_tunnel = read("construction.max_tunnel_length", 64);
		stop_on_town_road = read("construction.road_stop_on_town_road", 1) != 0;
		stop_on_rival_road = read("construction.road_stop_on_competitor_road", 1) != 0;

		local me = AIController;
		limit_of = {};
		limit_of[AIVehicle.VT_RAIL] <- modeLimit("use_rail", "vehicle.max_trains", "ai.ai_disable_veh_train");
		limit_of[AIVehicle.VT_ROAD] <- modeLimit("use_road", "vehicle.max_roadveh", "ai.ai_disable_veh_roadveh");
		limit_of[AIVehicle.VT_AIR] <- modeLimit("use_air", "vehicle.max_aircraft", "ai.ai_disable_veh_aircraft");
		limit_of[AIVehicle.VT_WATER] <- modeLimit("use_water", "vehicle.max_ships", "ai.ai_disable_veh_ship");

		cargo_scope = me.GetSetting("cargo_scope");
		keep_water = me.GetSetting("keep_water") != 0;
		Log.verbosity = me.GetSetting("log_level");
	}

	function modeLimit(own_setting, limit_setting, disable_setting) {
		if (AIController.GetSetting(own_setting) == 0) return 0;
		if (read(disable_setting, 0) != 0) return 0;
		return read(limit_setting, 0);
	}

	/* Vehicles of a type the company owns right now. */
	function fleetSize(vehicle_type) {
		return AIGroup.GetNumVehicles(AIGroup.GROUP_ALL, vehicle_type);
	}

	/* Vehicles of a type that may still be bought. */
	function slotsLeft(vehicle_type) {
		return limit_of[vehicle_type] - fleetSize(vehicle_type);
	}

	function cargoAllowed(cargo) {
		if (cargo_scope == 1) return Cargos.isTownMade(cargo);
		if (cargo_scope == 2) return !Cargos.isTownMade(cargo);
		return true;
	}
}
