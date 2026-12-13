/*
 * ttddotnut - water/water_line.nut
 * WaterLine: ships sailing between two docks. The game's own pathfinder
 * steers them, so the line only looks after its fleet, and watches for ships
 * reporting that they cannot find the way.
 */

class WaterLine extends FleetLine {
	static LOST_LIMIT = 3;     /* reports of lost ships after which the line is given up */
	static PAUSE_LIMIT = 730;  /* days a paused line waits for better times */

	sail = 0;                  /* tiles a ship sails one way */
	share = 100;               /* percent of the source's cargo the dock reaches */
	made_src = false;          /* this line built the dock at the source / the destination */
	made_dst = false;
	crowded_checks = 0;        /* checks in a row that found too many ships at the source dock */
	refused_checks = 0;        /* checks in a row that found the cargo not accepted */
	last_active = 0;           /* last day the line was not paused */
	lost_count = 0;            /* reports of lost ships that still count */
	lost_date = 0;
	lost_ship = -1;            /* the ship that reported last, and the order it was on */
	lost_order = -1;

	constructor() {
		::FleetLine.constructor();
		mode = "water";
	}

	/* Ships of the line lying at the source dock, emptiest first. */
	function atSourceDock() {
		local found = [];
		foreach (vehicle, _ in AIVehicleList_Group(group)) {
			if (AIVehicle.GetState(vehicle) != AIVehicle.VS_AT_STATION) continue;
			if (AIStation.GetStationID(AIOrder.GetOrderDestination(vehicle, AIOrder.ORDER_CURRENT)) != src_station) continue;
			found.append({ vehicle = vehicle, load = AIVehicle.GetCargoLoad(vehicle, cargo) });
		}
		return Util.sortAscending(found, "load");
	}

	/*
	 * One ship loading and one waiting its turn is how a dock should look.
	 * When more lie there at two checks running, the line has more ships than
	 * cargo: the emptiest of the surplus are sold.
	 */
	function trimIdle(tight) {
		local queue = atSourceDock();
		local keep = tight ? 1 : 2;
		if (queue.len() <= keep) {
			crowded_checks = 0;
			return 0;
		}
		if (++crowded_checks < 2) return 0;
		crowded_checks = 0;
		local surplus = queue.len() - keep;
		for (local i = 0; i < surplus; i++) recall(queue[i].vehicle);
		return surplus;
	}

	/* The context a fresh quote for this line needs: the route as it is and the chain it is part of. */
	function quoteContext() {
		local context = { sail = sail, own_fleet = fleetCount() };
		if (quote == null) return context;
		foreach (field in ["pay_distance", "transit_extra", "cascade", "onward_cost", "onward_fleet"]) {
			if (field in quote) context[field] <- quote[field];
		}
		return context;
	}

	function redesign() {
		local distance = quote != null ? quote.distance
			: AIMap.DistanceManhattan(AIBaseStation.GetLocation(src_station), AIBaseStation.GetLocation(dst_station));
		return ShipModel.best(cargo, distance, sourceSupply(cargo) * share / 100, two_way, quoteContext());
	}

	/* Days a ship may take to its next stop before it is thought to be astray. */
	function lostPatience() {
		return 30 + 2 * (quote == null ? 60 : quote.cruise_days);
	}

	function noteLost(vehicle) {
		local today = AIDate.GetCurrentDate();
		if (today - lost_date > 2 * lostPatience() + 100) lost_count = 0;
		lost_count++;
		lost_date = today;
		lost_ship = vehicle;
		lost_order = AIOrder.ResolveOrderPosition(vehicle, AIOrder.ORDER_CURRENT);
		Log.warn("a ship of " + label() + " cannot find its way (" + lost_count + ")");
		if (lost_count >= LOST_LIMIT) retire("(ships cannot find the way)");
	}

	/*
	 * A ship says it cannot find its way. One report means little (a ship
	 * fresh out of the depot may say so); repeated reports mean the sea
	 * between the docks is no longer open.
	 */
	function vehicleLost(vehicle) {
		if (state != Line.OPEN || AIVehicle.IsInDepot(vehicle)) return;
		noteLost(vehicle);
	}

	/* The game reports a lost ship once only: one that is still astray much later counts again. */
	function watchLost() {
		if (lost_ship == -1) return;
		if (!AIVehicle.IsValidVehicle(lost_ship) || AIVehicle.GetGroupID(lost_ship) != group) {
			lost_ship = -1;
			return;
		}
		if (AIDate.GetCurrentDate() - lost_date < lostPatience()) return;
		if (AIOrder.ResolveOrderPosition(lost_ship, AIOrder.ORDER_CURRENT) != lost_order) {
			lost_ship = -1;
			return;
		}
		noteLost(lost_ship);
	}

	/* On a two-way line the cargo has to be taken at both ends. */
	function destinationTakes() {
		if (!::FleetLine.destinationTakes()) return false;
		return !two_way || feeds != -1 || AICargoList_StationAccepting(src_station).HasItem(cargo);
	}

	/*
	 * A dock at the edge of a town can lose its acceptance when houses change.
	 * Ships then carry the same cargo to and fro for nothing, so after a month
	 * of that the line is paused; a pause that lasts two years ends the line.
	 */
	function watchAcceptance() {
		local today = AIDate.GetCurrentDate();
		if (state == Line.PAUSED) {
			if (today - last_active > PAUSE_LIMIT) retire("(the cargo is no longer accepted)");
			return;
		}
		last_active = today;
		if (state != Line.OPEN) return;
		if (destinationTakes()) refused_checks = 0;
		else if (++refused_checks >= 4) pause();
	}

	function tend() {
		::FleetLine.tend();
		if (building) return;
		watchAcceptance();
		if (state == Line.OPEN) watchLost();
	}

	/* Does another line use this depot? */
	function depotShared(depot) {
		foreach (other in Lines.ofMode("water")) {
			if (other != this && other.state < Line.GONE && (other.src_depot == depot || other.dst_depot == depot)) return true;
		}
		return false;
	}

	/*
	 * Take away the dock at one end. While other ships call there it stays,
	 * and the first of their lines takes over the duty of removing it.
	 */
	function clearEnd(station, made) {
		if (!AIStation.IsValidStation(station)) return;
		local others = 0;
		foreach (other in Lines.usingStation(station)) {
			if (other == this) continue;
			others++;
			if (other.mode != "water") continue;
			if (other.src_station == station) other.made_src = other.made_src || made;
			else other.made_dst = other.made_dst || made;
			return;
		}
		Harbour.removeDock(station);
		if (others > 0 || !made || !AIStation.IsValidStation(station)) return;
		/* What was added to our dock to reach further into the town goes too. */
		foreach (tile, _ in AITileList_StationType(station, AIStation.STATION_ANY)) {
			Act.patient(function():(tile) { return AITile.DemolishTile(tile); });
		}
	}

	function tearDown() {
		foreach (depot in [src_depot, dst_depot]) {
			if (depot != -1 && !depotShared(depot)) Harbour.removeDepot(depot);
		}
		clearEnd(src_station, made_src);
		clearEnd(dst_station, made_dst);
		if (src_key != null) Harbour.forgetPlace(src_key);
		Harbour.forgetPlace(dst_key != null ? dst_key : "S" + dst_station);
	}

	function pack() {
		local data = packFleet();
		data.sail <- sail;
		data.share <- share;
		data.made_src <- made_src;
		data.made_dst <- made_dst;
		data.last_active <- last_active;
		data.lost_count <- lost_count;
		data.lost_date <- lost_date;
		data.lost_ship <- lost_ship;
		data.lost_order <- lost_order;
		return data;
	}

	function unpack(data) {
		unpackFleet(data);
		sail = data.sail;
		share = data.share;
		made_src = data.made_src;
		made_dst = data.made_dst;
		last_active = data.last_active;
		lost_count = data.lost_count;
		lost_date = data.lost_date;
		lost_ship = data.lost_ship;
		lost_order = data.lost_order;
		Harbour.noteDepot(src_station, src_depot);
		Harbour.noteDepot(dst_station, dst_depot);
	}
}
