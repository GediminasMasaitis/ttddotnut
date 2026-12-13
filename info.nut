/*
 * ttddotnut - an OpenTTD AI.
 * Licensed under the GNU General Public License v3; see LICENSE.
 */

class TtdDotNutInfo extends AIInfo {
	function GetAuthor() { return "Gediminas Masaitis"; }
	function GetName() { return "ttddotnut"; }
	function GetShortName() { return "TDNT"; }
	function GetDescription() { return "A profit-driven AI that plans every route by its estimated return on investment and runs trains, road vehicles, aircraft and ships."; }
	function GetVersion() { return 1; }
	function MinVersionToLoad() { return 1; }
	function GetDate() { return "2026-12-13"; }
	function GetAPIVersion() { return "14"; }
	function GetURL() { return "https://github.com/GediminasMasaitis/ttddotnut"; }
	function CreateInstance() { return "TtdDotNut"; }

	function GetSettings() {
		AddSetting({ name = "use_rail", description = "Build railways", default_value = 1, flags = CONFIG_BOOLEAN | CONFIG_INGAME });
		AddSetting({ name = "use_road", description = "Build road vehicle routes", default_value = 1, flags = CONFIG_BOOLEAN | CONFIG_INGAME });
		AddSetting({ name = "use_air", description = "Build air routes", default_value = 1, flags = CONFIG_BOOLEAN | CONFIG_INGAME });
		AddSetting({ name = "use_water", description = "Build ship routes", default_value = 1, flags = CONFIG_BOOLEAN | CONFIG_INGAME });
		AddSetting({ name = "cargo_scope", description = "Which cargo to carry", default_value = 0, min_value = 0, max_value = 2, flags = CONFIG_INGAME });
		AddLabels("cargo_scope", { _0 = "Everything", _1 = "Passengers and mail only", _2 = "Freight only" });
		AddSetting({ name = "keep_water", description = "Never fill in sea or rivers", default_value = 1, flags = CONFIG_BOOLEAN | CONFIG_INGAME });
		AddSetting({ name = "log_level", description = "Log detail", default_value = 2, min_value = 0, max_value = 3, flags = CONFIG_INGAME });
		AddLabels("log_level", { _0 = "Errors", _1 = "Warnings", _2 = "Normal", _3 = "Debug" });
	}
}

RegisterAI(TtdDotNutInfo());
