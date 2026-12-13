/*
 * ttddotnut - an OpenTTD AI.
 * Licensed under the GNU General Public License v3; see LICENSE.
 *
 * main.nut only wires the modules together; the behaviour lives in the folders:
 *   kernel/     logging, time, settings, money, command helpers
 *   world/      map, terrain, cargo, towns and industries
 *   economy/    route appraisal and planning
 *   transport/  what all lines have in common, the mode registry
 *   rail/ road/ air/ water/   one folder per transport mode
 *   ops/        the main loop
 */

require("kernel/log.nut");
require("kernel/util.nut");
require("kernel/clock.nut");
require("kernel/rules.nut");
require("kernel/bank.nut");
require("kernel/act.nut");
require("world/grid.nut");
require("world/cargo.nut");
require("world/land.nut");
require("world/node.nut");
require("world/atlas.nut");
require("economy/econ.nut");
require("economy/planner.nut");
require("transport/modes.nut");
require("transport/line.nut");
require("transport/fleet_line.nut");
require("rail/rail.nut");
require("road/road.nut");
require("air/air.nut");
require("water/water.nut");
require("ops/director.nut");

class TtdDotNut extends AIController {
	static SAVE_VERSION = 1;

	loaded = null;         /* savegame data waiting to be applied */
	ready = false;

	function Start() {
		Grid.setup();
		Cargos.setup();
		Rules.refresh();
		Bank.setup();
		Land.setup();
		Atlas.setup();
		Lines.setup();
		Planner.setup();
		Director.setup();
		foreach (mode in Modes.list) {
			if ("setup" in mode) mode.setup();
		}
		AICompany.SetAutoRenewStatus(false);
		nameCompany();
		if (loaded != null) applySave(loaded);
		loaded = null;
		ready = true;
		Log.info("ttddotnut is running: " + Modes.list.len() + " transport modes, " + Lines.all.len() + " lines");

		Duty.job = function() { Director.upkeep(); };
		Director.run();
	}

	function nameCompany() {
		if (AICompany.GetName(AICompany.COMPANY_SELF).find("ttddotnut") != null) return;
		if (AICompany.SetName("ttddotnut")) return;
		for (local n = 2; n < 16; n++) {
			if (AICompany.SetName("ttddotnut #" + n)) return;
		}
	}

	function Save() {
		if (!ready) return loaded != null ? loaded : {};
		local modes = {};
		foreach (mode in Modes.list) {
			if ("pack" in mode) modes[mode.key] <- mode.pack();
		}
		return {
			version = SAVE_VERSION,
			lines = Lines.pack(),
			atlas = Atlas.pack(),
			director = Director.pack(),
			journals = Act.packOpen(),
			modes = modes
		};
	}

	function Load(version, data) {
		loaded = data;
	}

	function applySave(data) {
		if (!("version" in data) || data.version != SAVE_VERSION) return;
		Atlas.unpack(data.atlas);
		foreach (mode in Modes.list) {
			if ("unpack" in mode && mode.key in data.modes) mode.unpack(data.modes[mode.key]);
		}
		Lines.unpack(data.lines);
		Director.unpack(data.director);
		/* Whatever was half built when the game was saved comes off the map. */
		Act.undoLoaded(data.journals);
	}
}
