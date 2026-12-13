/*
 * ttddotnut - kernel/act.nut
 * Doing things in the game world.
 *
 * Act     - wrappers that run a build command with the money raised first and
 *           with retries while a vehicle blocks the tile.
 * Journal - an undo log. Everything a construction puts on the map is noted,
 *           so a failed construction can be taken off the map again. Records
 *           are plain arrays, which lets an unfinished journal go into a save.
 *
 * A "command" is a function without arguments that calls one API build
 * function and returns its result.
 */

Act <- {
	last_error = 0,        /* AIError code of the latest failure seen by a wrapper */
	open_journals = [],    /* journals of constructions that are still in progress */

	/* Run a command, retrying for a while when a vehicle is in the way. */
	function patient(command) {
		for (local tries = 0; tries < 100; tries++) {
			if (command()) return true;
			last_error = AIError.GetLastError();
			if (last_error != AIError.ERR_VEHICLE_IN_THE_WAY) return false;
			AIController.Sleep(3);
		}
		return false;
	}

	/*
	 * What a command would cost, measured in test mode.
	 * -1 when it cannot be done for a reason other than lack of cash.
	 */
	function quote(command) {
		local test = AITestMode();
		local costs = AIAccounting();
		if (!command()) {
			last_error = AIError.GetLastError();
			if (last_error != AIError.ERR_NOT_ENOUGH_CASH) return -1;
		}
		return costs.GetCosts();
	}

	/* True when the command would succeed (money aside). */
	function feasible(command) {
		return quote(command) >= 0;
	}

	/* Raise the money a command needs, then run it for real. */
	function paid(command) {
		local cost = quote(command);
		if (cost < 0) return false;
		if (Bank.beyondMeans(cost)) {
			last_error = AIError.ERR_NOT_ENOUGH_CASH;
			return false;
		}
		local exec = AIExecMode();
		local need = cost + Bank.priced(1000);
		for (local tries = 0; tries < 12; tries++) {
			if (!Bank.await(need)) {
				last_error = AIError.ERR_NOT_ENOUGH_CASH;
				return false;
			}
			if (command()) return true;
			last_error = AIError.GetLastError();
			if (last_error != AIError.ERR_NOT_ENOUGH_CASH) return false;
			/* The test run can underestimate (terraforming, dragging); ask for more. */
			need += Bank.priced(10000);
		}
		return false;
	}

	/* The usual way to build: money first, patience with vehicles. */
	function build(command) {
		for (local tries = 0; tries < 100; tries++) {
			if (paid(command)) return true;
			if (last_error != AIError.ERR_VEHICLE_IN_THE_WAY) return false;
			AIController.Sleep(3);
		}
		return false;
	}

	/*
	 * Buy a vehicle: `command` returns a vehicle id. The price is raised first.
	 * Returns the id, or -1.
	 */
	function buy(command, price) {
		local exec = AIExecMode();
		local need = price;
		for (local tries = 0; tries < 6; tries++) {
			if (!Bank.await(need, 120)) {
				last_error = AIError.ERR_NOT_ENOUGH_CASH;
				return -1;
			}
			local vehicle = command();
			if (AIVehicle.IsValidVehicle(vehicle)) return vehicle;
			last_error = AIError.GetLastError();
			if (last_error != AIError.ERR_NOT_ENOUGH_CASH) return -1;
			need += Bank.priced(10000);
		}
		return -1;
	}

	function refusedByTown() {
		return last_error == AIError.ERR_LOCAL_AUTHORITY_REFUSES;
	}

	function errorText() {
		return AIError.GetLastErrorString();
	}

	/* Start an undo log for a construction; it is tracked until closed. */
	function begin() {
		local journal = Journal();
		open_journals.append(journal);
		return journal;
	}

	/* The construction is finished and stays. */
	function commit(journal) {
		drop(journal);
		journal.clear();
	}

	/* The construction failed: take it off the map. */
	function abort(journal) {
		drop(journal);
		journal.undo();
	}

	function drop(journal) {
		foreach (index, entry in open_journals) {
			if (entry == journal) {
				open_journals.remove(index);
				return;
			}
		}
	}

	function packOpen() {
		local out = [];
		foreach (journal in open_journals) out.append(journal.records);
		return out;
	}

	/* After a load: whatever was half built when the game was saved is removed. */
	function undoLoaded(data) {
		if (data == null) return;
		for (local i = data.len() - 1; i >= 0; i--) {
			local journal = Journal();
			journal.records = data[i];
			journal.undo();
		}
	}
}

class Journal {
	records = null;

	constructor() {
		records = [];
	}

	/* A tile to bulldoze (stations, depots, anything that sits on one tile). */
	function tile(where) { records.append(["tile", where]); }
	/* A rail piece on `where` connecting its neighbours `from` and `to`. */
	function rail(from, where, to) { records.append(["rail", from, where, to]); }
	function signal(where, front) { records.append(["signal", where, front]); }
	function bridge(head) { records.append(["bridge", head]); }
	function tunnel(mouth) { records.append(["tunnel", mouth]); }
	/* A stretch of road built between two tiles in one line. */
	function road(from, to) { records.append(["road", from, to]); }
	function vehicle(id) { records.append(["vehicle", id]); }

	function isEmpty() { return records.len() == 0; }

	/* Take over the records of another journal (it is emptied). */
	function absorb(other) {
		foreach (record in other.records) records.append(record);
		other.records = [];
	}

	function clear() {
		records = [];
	}

	/* Remove everything noted, newest first. Failures are ignored. */
	function undo() {
		local exec = AIExecMode();
		for (local i = records.len() - 1; i >= 0; i--) {
			local r = records[i];
			switch (r[0]) {
				case "tile":
					if (AICompany.IsMine(AITile.GetOwner(r[1]))) {
						Act.patient(function():(r) { return AITile.DemolishTile(r[1]); });
					}
					break;
				case "rail":
					Act.patient(function():(r) { return AIRail.RemoveRail(r[1], r[2], r[3]); });
					break;
				case "signal":
					AIRail.RemoveSignal(r[1], r[2]);
					break;
				case "bridge":
					if (AIBridge.IsBridgeTile(r[1]) && AICompany.IsMine(AITile.GetOwner(r[1]))) {
						Act.patient(function():(r) { return AIBridge.RemoveBridge(r[1]); });
					}
					break;
				case "tunnel":
					if (AITunnel.IsTunnelTile(r[1]) && AICompany.IsMine(AITile.GetOwner(r[1]))) {
						Act.patient(function():(r) { return AITunnel.RemoveTunnel(r[1]); });
					}
					break;
				case "road":
					Act.patient(function():(r) { return AIRoad.RemoveRoad(r[1], r[2]); });
					break;
				case "vehicle":
					if (AIVehicle.IsValidVehicle(r[1])) {
						if (AIVehicle.IsStoppedInDepot(r[1])) AIVehicle.SellVehicle(r[1]);
						else AIVehicle.SendVehicleToDepot(r[1]);
					}
					break;
			}
		}
		records = [];
	}
}
