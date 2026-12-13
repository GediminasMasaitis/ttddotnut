/*
 * ttddotnut - water/water.nut
 * Entry file of the water mode. The mode registers itself here.
 *
 * Ships sail between docks on the natural coast of one sea (and the docks
 * some industries bring along); the game's own pathfinder steers them. No
 * canals, locks or buoys are built.
 *   sea_chart.nut   which open water hangs together and how far it is by sea
 *   ship_model.nut  ship models and the quote for a sea route
 *   harbour.nut     finding and building docks and depots
 *   water_line.nut  the line class
 */

require("sea_chart.nut");
require("ship_model.nut");
require("harbour.nut");
require("water_line.nut");

Water <- {
	key = "water",
	vehicle_type = AIVehicle.VT_WATER,
	new_line_share = 90,
	MIN_SUPPLY = 20,       /* a dock that reaches less cargo a month than this is not worth a line */
	MIN_ROI = 150,         /* ships are slow to pay back: below this return a line is not started */
	dry = false,           /* the map has no sea to speak of */
	globals = this,        /* the root table, to see which optional modules are loaded */

	function setup() {
		SeaChart.setup();
		ShipModel.setup();
		Harbour.setup();
		dry = !SeaChart.anySea();
		if (dry) Log.info("no sea on this map: ships stay out of the plans");
	}

	function quote(cargo, distance, supply, two_way, hints) {
		if (dry) return null;
		return ShipModel.best(cargo, distance, supply, two_way, null);
	}

	function resize(q) {
		return ShipModel.resize(q);
	}

	/*
	 * Ships can link two places when each has a shore for a dock and the two
	 * docks look out on the same sea. The quote is then redone for the docks
	 * found: the distance between them, the way round the land, and the part
	 * of the place's cargo the dock reaches.
	 */
	function suits(q, from_tile, to_tile) {
		local a = Harbour.placeAt(from_tile);
		if (a == null) return false;
		local b;
		if ("feeder" in q) b = AITile.IsStationTile(to_tile) ? Harbour.stationPlace(AIStation.GetStationID(to_tile)) : null;
		else b = Harbour.placeAt(to_tile);
		if (b == null) return false;
		local link = Harbour.link(a, b, q.cargo, q.two_way);
		if (link == null) return false;
		q.supply = q.supply * link.share / 100;
		if (q.supply < MIN_SUPPLY) return false;
		q.sail <- link.sail;
		q.distance = link.distance;
		if (!("feeder" in q)) q.pay_distance = link.distance;
		ShipModel.resize(q);
		return q.roi >= MIN_ROI;
	}

	/* ---- building ---- */

	/* Which end keeps two places from being linked. */
	function obstacle(a, b, cargo, two_way) {
		if (Harbour.sitesFor(a, cargo, true, two_way).len() == 0) return "site_src";
		if (Harbour.sitesFor(b, cargo, two_way, true).len() == 0) return "site_dst";
		return "path";
	}

	/* The quote for the line as it is going to be built. */
	function design(plan, link) {
		local planned = plan.quote;
		local supply = Util.greater(plan.supply, plan.src.prospect(plan.cargo, key)) * link.share / 100;
		local context = {
			sail = link.sail,
			pay_distance = plan.kind == "feeder" ? planned.pay_distance : link.distance
		};
		foreach (field in ["transit_extra", "cascade", "onward_cost", "onward_fleet"]) context[field] <- planned[field];
		return ShipModel.best(plan.cargo, link.distance, supply, plan.two_way, context);
	}

	/* Undo a construction that did not work out; the town's refusal, if any, stays on record. */
	function giveUp(plan, journal, place, reason) {
		local error = Act.last_error;
		Act.abort(journal);
		Act.last_error = error;
		if (place != null) Harbour.forgetPlace(place.key);
		plan.failure = reason;
		return null;
	}

	/* Let a new dock in a town collect from more of the town. */
	function widen(station, place, cargo) {
		if (place.kind != "town" || !Cargos.isTownMade(cargo) || !Rules.distant_join) return;
		if ("TownReach" in globals) TownReach.widen(station, place.id);
	}

	/* The line object for a plan whose docks stand. */
	function newLine(plan, link, src, dst) {
		local feeder = plan.kind == "feeder";
		local line = WaterLine();
		line.cargo = plan.cargo;
		line.cargos = [plan.cargo];
		line.two_way = plan.two_way;
		line.src_station = src;
		line.dst_station = dst;
		line.src_key = plan.src.key;
		line.dst_key = feeder ? null : plan.dst.key;
		line.feeds = feeder ? plan.into : -1;
		line.sail = link.sail;
		line.share = link.share;
		line.made_src = link.src.station == -1;
		line.made_dst = link.dst.station == -1 && !feeder;
		line.design_date = AIDate.GetCurrentDate();
		line.last_active = line.design_date;
		return line;
	}

	/* Enrol the line and send out its first ship; false when no ship could be bought. */
	function commission(line) {
		Lines.enroll(line);
		line.building = true;
		local sailing = line.launch();
		line.building = false;
		if (sailing) return true;
		Lines.forget(line);
		AIGroup.DeleteGroup(line.group);
		return false;
	}

	function build(plan) {
		local cargo = plan.cargo;
		local a = Harbour.nodePlace(plan.src);
		local b = plan.kind == "feeder" ? Harbour.stationPlace(plan.station) : Harbour.nodePlace(plan.dst);
		local link = Harbour.link(a, b, cargo, plan.two_way);
		if (link == null) {
			plan.failure = obstacle(a, b, cargo, plan.two_way);
			return null;
		}
		if (Bank.reach() < Harbour.outlay() + plan.quote.price) {
			plan.failure = "money";
			return null;
		}

		local journal = Act.begin();
		local dst = Harbour.raise(link.dst, journal);
		if (dst == -1) return giveUp(plan, journal, b, "site_dst");
		local src = Harbour.raise(link.src, journal);
		if (src == -1) return giveUp(plan, journal, a, "site_src");
		local line = newLine(plan, link, src, dst);
		line.src_depot = Harbour.depotFor(src, journal);
		if (line.src_depot == -1) return giveUp(plan, journal, a, "site_src");
		line.dst_depot = Harbour.depotFor(dst, journal);
		/* With a depot at hand the ships' true capacities are known. */
		line.quote = design(plan, link);
		if (line.quote == null) return giveUp(plan, journal, null, "other");
		if (!commission(line)) {
			return giveUp(plan, journal, null, Act.last_error == AIError.ERR_NOT_ENOUGH_CASH ? "money" : "other");
		}

		Act.commit(journal);
		Harbour.forgetPlace(a.key);
		Harbour.forgetPlace(b.key);
		if (line.made_src) widen(src, a, cargo);
		if (line.made_dst) widen(dst, b, cargo);
		Log.info("docks at " + Grid.text(link.src.tile) + " and " + Grid.text(link.dst.tile) + ", " + link.sail + " tiles by sea");
		return line;
	}

	function restore(data) {
		local line = WaterLine();
		line.unpack(data);
		return line;
	}
}

Modes.register(Water);
