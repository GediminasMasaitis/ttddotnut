/*
 * ttddotnut - air/airports.nut
 * Airports: what each type can handle, whether a place still has room for
 * one, finding and levelling a site, building, sharing between lines and
 * taking an airport off the map again.
 *
 * A "site" is a table { tile, type, score, rough, target, refused }: `tile` is
 * the top corner of the footprint, `target` the height the ground must be
 * levelled to first (-1 when it can be built on as it is), `rough` the number
 * of corners that are off that height, `refused` tells that the town council
 * has to be won over first.
 */

Airports <- {
	FINE = 0,              /* trial build: can be built as the ground is */
	SLOPED = 1,            /* needs levelling */
	REFUSED = 2,           /* the town council says no (rating) */
	HOPELESS = 3,

	kinds = null,          /* airport type -> { level, span, terminals, big } */
	order = null,          /* airport types, smallest first */
	level_bans = null,     /* Memo "place tile:type": no site for this type was found there */
	fields = null,         /* station -> top tile of its airport */
	busy = false,          /* a line is being built; its airports are not yet in use */

	function setup() {
		kinds = {};
		order = [];
		fields = {};
		level_bans = Memo();
		/* span: days between arrivals the type copes with; big: takes fast jets */
		addKind(AIAirport.AT_SMALL, 20, 2, false);
		addKind(AIAirport.AT_COMMUTER, 16, 3, false);
		addKind(AIAirport.AT_LARGE, 10, 3, true);
		addKind(AIAirport.AT_METROPOLITAN, 8, 3, true);
		addKind(AIAirport.AT_INTERNATIONAL, 5, 6, true);
		addKind(AIAirport.AT_INTERCON, 4, 8, true);
	}

	function addKind(type, span, terminals, big) {
		order.append(type);
		kinds[type] <- { level = order.len(), span = span, terminals = terminals, big = big };
	}

	/* ---- the types on offer ---- */

	/* Types that can be built today, smallest first. */
	function available() {
		local out = [];
		foreach (type in order) {
			if (AIAirport.IsValidAirportType(type)) out.append(type);
		}
		return out;
	}

	/* The given type and every smaller one on offer, largest first. */
	function downFrom(type) {
		local out = [];
		local top = kinds[type].level;
		for (local i = order.len() - 1; i >= 0; i--) {
			local other = order[i];
			if (kinds[other].level <= top && AIAirport.IsValidAirportType(other)) out.append(other);
		}
		return out;
	}

	function lesser(a, b) {
		return kinds[a].level <= kinds[b].level ? a : b;
	}

	/* What two airports cost to put up; levelling roughly doubles the bare price. */
	function pairCost(type) {
		return AIAirport.GetPrice(type) * 4;
	}

	function yearlyUpkeep(type) {
		if (!Rules.infra_upkeep) return 0;
		return AIAirport.GetMonthlyMaintenanceCost(type) * 24;
	}

	/* Share of the Manhattan distance an aircraft really flies, in thousandths. */
	function flightFactor(from, to) {
		local dx = abs(Grid.xOf(from) - Grid.xOf(to));
		local dy = abs(Grid.yOf(from) - Grid.yOf(to));
		if (dx + dy == 0) return 1000;
		local major = dx > dy ? dx : dy;
		local minor = dx + dy - major;
		return (1000 * major + 414 * minor) / (dx + dy);
	}

	/* ---- airports that exist ---- */

	/* The top tile of the airport of a station, or -1. */
	function fieldOf(station) {
		if (station in fields) {
			local known = fields[station];
			if (AIAirport.IsAirportTile(known) && AIStation.GetStationID(known) == station) return known;
			delete fields[station];
		}
		if (!AIStation.IsValidStation(station) || !AIStation.HasStationType(station, AIStation.STATION_AIRPORT)) return -1;
		local tiles = AITileList_StationType(station, AIStation.STATION_AIRPORT);
		if (tiles.IsEmpty()) return -1;
		tiles.Sort(AIList.SORT_BY_ITEM, true);
		local top = tiles.Begin();
		fields[station] <- top;
		return top;
	}

	function typeOf(station) {
		local tile = fieldOf(station);
		if (tile == -1) return null;
		local type = AIAirport.GetAirportType(tile);
		return (type in kinds) ? type : null;
	}

	function hangarOf(station) {
		local tile = fieldOf(station);
		if (tile == -1 || AIAirport.GetNumHangars(tile) < 1) return -1;
		return AIAirport.GetHangarOfAirport(tile);
	}

	/* Air lines flying to a station. */
	function usersOf(station) {
		local out = [];
		foreach (line in Lines.usingStation(station)) {
			if (line.mode == "air" && line.state < Line.ENDING) out.append(line);
		}
		return out;
	}

	/* Days between arrivals the lines at an airport must keep, as it is used now. */
	function spanAt(station, extra_users = 0) {
		local type = typeOf(station);
		if (type == null) return 30;
		local users = usersOf(station).len() + extra_users;
		return kinds[type].span * (users < 1 ? 1 : users);
	}

	/* Landings a year a line brings to each of its airports. */
	function landingsOf(line) {
		local q = line.quote;
		if (q == null) return 0.0;
		local planes = Util.greater(line.fleetCount(), q.fleet);
		local trip = 2 * (q.cruise_days + q.load_days);
		return 365.0 * planes / (trip < 1 ? 1 : trip);
	}

	/*
	 * May one more line, wanting at least `type` and loading `cargo`, use this
	 * airport? Every line may keep an aircraft waiting for its load, so one
	 * terminal must stay free, and the runway must be less than half taken.
	 */
	function sharable(station, type, cargo) {
		local own = typeOf(station);
		if (own == null || kinds[own].level < kinds[type].level) return false;
		local users = usersOf(station);
		if (users.len() >= kinds[own].terminals - 1) return false;
		local landings = 0.0;
		foreach (line in users) {
			if (line.carries(cargo) && (line.two_way || line.src_station == station)) return false;
			landings += landingsOf(line);
		}
		return landings * 2 <= 365.0 / kinds[own].span;
	}

	/*
	 * The airports our lines have at the place (given by its node tile), in
	 * the order shareAt() tries them; one that two lines use is listed twice.
	 */
	function airportsAt(place) {
		local out = [];
		local nodes = Atlas.nodes;
		local ending = Line.ENDING;
		foreach (line in Lines.ofMode("air")) {
			if (line.state >= ending) continue;
			local key = line.src_key;
			if (key != null && ((key in nodes) ? nodes[key] : Atlas.node(key)).tile() == place) out.append(line.src_station);
			key = line.dst_key;
			if (key != null && ((key in nodes) ? nodes[key] : Atlas.node(key)).tile() == place) out.append(line.dst_station);
		}
		return out;
	}

	/* An airport of ours at the place (given by its node tile) that can take another line, or -1. */
	function shareAt(place, type, cargo) {
		foreach (station in airportsAt(place)) {
			if (sharable(station, type, cargo)) return station;
		}
		return -1;
	}

	/* Aircraft at the terminals of an airport, and aircraft about to land there. */
	function traffic(station) {
		local field = fieldOf(station);
		local standing = 0;
		local arriving = 0;
		foreach (vehicle, _ in AIVehicleList_Station(station)) {
			local state = AIVehicle.GetState(vehicle);
			local where = AIVehicle.GetLocation(vehicle);
			if (state == AIVehicle.VS_AT_STATION) {
				if (AIStation.GetStationID(where) == station) standing++;
			} else if (state == AIVehicle.VS_RUNNING && AIMap.DistanceMax(where, field) <= 12) {
				local target = AIOrder.GetOrderDestination(vehicle, AIOrder.ORDER_CURRENT);
				if (AIMap.IsValidTile(target) && AIStation.GetStationID(target) == station) arriving++;
			}
		}
		return { standing = standing, arriving = arriving };
	}

	/*
	 * Is the airport busy enough that another aircraft would only queue?
	 * True when its terminals are (all but one) taken or arrivals are stacking up.
	 */
	function crowded(station) {
		local type = typeOf(station);
		if (type == null) return true;
		local now = traffic(station);
		return now.standing >= kinds[type].terminals - 1 || now.arriving >= 2;
	}

	/* Every terminal holds an aircraft: whatever arrives has to circle. */
	function blocked(station) {
		local type = typeOf(station);
		return type != null && traffic(station).standing >= kinds[type].terminals;
	}

	/* ---- how much of a town an airport collects from ---- */

	/*
	 * Percentage of a town's cargo that would reach one airport of the type at
	 * its edge. A small town fits into the catchment whole; of a big one only
	 * the near side does. Street stops joined to the airport (TownReach) add
	 * about half as much again, as far as the station spread lets them go.
	 */
	function townShare(town, type) {
		local houses = AITown.GetHouseCount(town);
		local within = kinds[type].big ? 14 + houses / 5 : 12 + houses / 6;
		if (Rules.distant_join && AirMode.loaded("TownReach")) within = within * 3 / 2;
		return within >= houses ? 100 : 100 * within / houses;
	}

	/* The same for a station that stands: producing tiles in its catchment against the houses of the town. */
	function catchShare(station, town, cargo) {
		local reached = AITileList_StationCoverage(station);
		reached.Valuate(AITile.GetCargoProduction, cargo, 1, 1, 0);
		reached.KeepAboveValue(0);
		local caught = reached.Count();
		local houses = AITown.GetHouseCount(town);
		return caught >= houses ? 100 : 100 * caught / houses;
	}

	/* ---- permission ---- */

	/* A rough town radius, for looking around a town. */
	function townRadius(town) {
		return 4 + (sqrt(AITown.GetPopulation(town).tofloat()) / 10).tointeger();
	}

	/* Would the town in charge of an airport at `tile` accept it? */
	function quietAt(tile, type) {
		local town = AIAirport.GetNearestTown(tile, type);
		if (!AITown.IsValidTown(town)) return false;
		return AITown.GetAllowedNoise(town) >= AIAirport.GetNoiseLevelIncrease(tile, type);
	}

	/* Is there room for a new airport of this type around the place? */
	function slotAt(place, type) {
		local town = AITile.GetClosestTown(place);
		if (!Rules.airport_noise) return AITown.GetAllowedNoise(town) >= 1;
		/* With noise limits the answer depends on the distance: try the town's four sides. */
		local away = AITown.GetLocation(town) == place ? townRadius(town) + 2 : 3;
		for (local heading = 0; heading < 4; heading++) {
			local probe = Grid.ahead(place, heading, away);
			if (probe != -1 && quietAt(probe, type)) return true;
		}
		return false;
	}

	function banLevel(place, type) {
		local level = kinds[type].level;
		foreach (other in order) {
			if (kinds[other].level >= level) level_bans.remember(place + ":" + other, 1000);
		}
	}

	/* Types on offer that the place can take: a free slot, or an own airport with room. */
	function typesAt(place, cargo) {
		local out = [];
		local own = null;      /* our airports at the place: the same for every type, so listed once, when first needed */
		foreach (type in order) {
			if (!AIAirport.IsValidAirportType(type)) continue;
			if (level_bans.has(place + ":" + type)) continue;
			if (slotAt(place, type)) {
				out.append(type);
				continue;
			}
			if (own == null) own = airportsAt(place);
			foreach (station in own) {
				if (sharable(station, type, cargo)) {
					out.append(type);
					break;
				}
			}
		}
		return out;
	}

	/* ---- finding a site ---- */

	/* Top corners worth a look for a footprint of w x h around a node. */
	function searchArea(node, w, h, r, gives) {
		local x0, y0, x1, y1;
		if (node.isTown()) {
			local center = node.tile();
			local reach = townRadius(node.id) + r;
			x0 = Grid.xOf(center) - reach - w + 1;
			y0 = Grid.yOf(center) - reach - h + 1;
			x1 = Grid.xOf(center) + reach;
			y1 = Grid.yOf(center) + reach;
		} else {
			local ring = gives ? AITileList_IndustryProducing(node.id, r) : AITileList_IndustryAccepting(node.id, r);
			if (ring.IsEmpty()) return ring;
			ring.Valuate(AIMap.GetTileX);
			ring.Sort(AIList.SORT_BY_VALUE, true);
			x0 = ring.GetValue(ring.Begin()) - w + 1;
			ring.Sort(AIList.SORT_BY_VALUE, false);
			x1 = ring.GetValue(ring.Begin());
			ring.Valuate(AIMap.GetTileY);
			ring.Sort(AIList.SORT_BY_VALUE, true);
			y0 = ring.GetValue(ring.Begin()) - h + 1;
			ring.Sort(AIList.SORT_BY_VALUE, false);
			y1 = ring.GetValue(ring.Begin());
		}
		local list = AITileList();
		/* Keep off the map edge; levelling needs the room. */
		x0 = Util.clamp(x0, 3, Grid.width - w - 3);
		y0 = Util.clamp(y0, 3, Grid.height - h - 3);
		x1 = Util.clamp(x1, x0, Grid.width - w - 3);
		y1 = Util.clamp(y1, y0, Grid.height - h - 3);
		list.AddRectangle(Grid.at(x0, y0), Grid.at(x1, y1));
		return list;
	}

	/* What a test build says about putting the type on a tile. */
	function trial(tile, type) {
		local test = AITestMode();
		if (AIAirport.BuildAirport(tile, type, AIStation.STATION_NEW)) return FINE;
		local problem = AIError.GetLastError();
		if (problem == AIError.ERR_NOT_ENOUGH_CASH) return FINE;
		if (problem == AIError.ERR_FLAT_LAND_REQUIRED || problem == AIError.ERR_LAND_SLOPED_WRONG) return SLOPED;
		if (problem == AIError.ERR_LOCAL_AUTHORITY_REFUSES) return REFUSED;
		return HOPELESS;
	}

	/*
	 * How to make a rectangle flat: { target, rough }, or null when the ground
	 * is too uneven or a corner next to water would have to be raised.
	 */
	function grading(tile, w, h) {
		local target = Land.levelTarget(tile, w, h);
		if (target < 0) return null;
		local rough = 0;
		for (local dy = 0; dy <= h; dy++) {
			local row = tile + dy * Grid.width;
			for (local dx = 0; dx <= w; dx++) {
				local height = AITile.GetCornerHeight(row + dx, AITile.CORNER_N);
				if (height == target) continue;
				if (height < target && Land.vertexWet(row + dx)) return null;
				rough++;
			}
		}
		return { target = target, rough = rough };
	}

	/* Look closely at one footprint; a site, or null when it will not do. */
	function examine(tile, type, w, h) {
		if (!Land.freeRect(tile, w, h) || !quietAt(tile, type)) return null;
		local verdict = trial(tile, type);
		if (verdict == HOPELESS) return null;
		local site = { tile = tile, type = type, score = 0, rough = 0, target = -1, refused = verdict == REFUSED };
		if (verdict == FINE) return site;
		local work = grading(tile, w, h);
		if (work == null) return null;
		if (work.rough == 0) return site;
		/* Ask the game corner by corner before any money goes into the ground. */
		if (!Land.level(tile, w, h, work.target, true)) return null;
		site.target = work.target;
		site.rough = work.rough;
		return site;
	}

	/*
	 * The best places for an airport of `type` at a node, at most three, best
	 * first. `gives` / `takes`: the airport must collect / deliver the cargo.
	 * Ranked by what lies in the catchment, less the levelling needed and the
	 * distance from the middle of the place.
	 */
	function scout(node, type, cargo, gives, takes) {
		local w = AIAirport.GetAirportWidth(type);
		local h = AIAirport.GetAirportHeight(type);
		local r = AIAirport.GetAirportCoverageRadius(type);
		local list = searchArea(node, w, h, r, gives);
		list.Valuate(AITile.IsBuildableRectangle, w, h);
		list.KeepValue(1);
		if (takes) {
			list.Valuate(AITile.GetCargoAcceptance, cargo, w, h, r);
			list.KeepAboveValue(7);
		}
		if (gives) {
			list.Valuate(AITile.GetCargoProduction, cargo, w, h, r);
			list.KeepAboveValue(0);
		}
		list.Sort(AIList.SORT_BY_VALUE, false);

		local center = node.tile();
		local found = [];
		local looked = 0;
		foreach (tile, worth in list) {
			/* Levelling and distance only take away: stop once nothing can beat the third. */
			if (found.len() >= 3 && worth * 10 <= found[2].score) break;
			if (++looked > 40) break;
			local site = examine(tile, type, w, h);
			if (site == null) continue;
			local middle = tile + (h / 2) * Grid.width + w / 2;
			site.score = worth * 10 - site.rough * 6 - (site.refused ? 60 : 0) - Grid.manhattan(center, middle);
			/* Acceptance that only just suffices is lost when one house is rebuilt. */
			if (takes && gives && AITile.GetCargoAcceptance(tile, cargo, w, h, r) < 12) site.score -= 30;
			found.append(site);
			Util.sortDescending(found, "score");
			if (found.len() > 3) found.pop();
		}
		return found;
	}

	/* ---- building and removing ---- */

	/* Level the ground if needed and build the airport of a site. Returns the station or -1. */
	function construct(site) {
		local tile = site.tile;
		local type = site.type;
		local council = AITile.GetTownAuthority(tile);
		local courted = false;
		if (site.refused && AITown.IsValidTown(council)) {
			if (!Land.pleaseTown(council, AITown.TOWN_RATING_POOR)) {
				Act.last_error = AIError.ERR_LOCAL_AUTHORITY_REFUSES;
				return -1;
			}
			courted = true;
		}
		if (site.target >= 0) {
			local w = AIAirport.GetAirportWidth(type);
			local h = AIAirport.GetAirportHeight(type);
			if (!Land.level(tile, w, h, site.target)) return -1;
		}
		local command = function():(tile, type) { return AIAirport.BuildAirport(tile, type, AIStation.STATION_NEW); };
		if (!Act.build(command)) {
			if (courted || !Act.refusedByTown() || !AITown.IsValidTown(council)) return -1;
			/* Trees mend the company's standing with the council; then one more try. */
			if (!Land.pleaseTown(council, AITown.TOWN_RATING_POOR) || !Act.build(command)) return -1;
		}
		return AIStation.GetStationID(tile);
	}

	/* Build on the first site that works out; the airport is noted in the journal. */
	function raise(sites, journal) {
		foreach (site in sites) {
			local station = construct(site);
			if (station == -1) continue;
			journal.tile(site.tile);
			Log.debug("airport at " + Grid.text(site.tile) + ", score " + site.score + ", " + site.rough + " corners levelled");
			return station;
		}
		return -1;
	}

	/* Take an airport, and the stops that were joined to it, off the map. */
	function remove(station) {
		local field = fieldOf(station);
		if (field != -1) {
			Act.patient(function():(field) { return AIAirport.RemoveAirport(field); });
			if (station in fields) delete fields[station];
		}
		if (!AIStation.IsValidStation(station)) return;
		local stops = AITileList_StationType(station, AIStation.STATION_BUS_STOP);
		stops.AddList(AITileList_StationType(station, AIStation.STATION_TRUCK_STOP));
		foreach (tile, _ in stops) AIRoad.RemoveRoadStation(tile);
	}

	/*
	 * Airports nothing flies to any more hold a town's goodwill for nothing:
	 * remove them. Aircraft that belong to no line go to a hangar and are sold.
	 */
	function sweep() {
		if (busy) return;
		local aircraft = AIVehicleList();
		aircraft.Valuate(AIVehicle.GetVehicleType);
		aircraft.KeepValue(AIVehicle.VT_AIR);
		foreach (vehicle, _ in aircraft) {
			if (Lines.ofVehicle(vehicle) != null) continue;
			if (AIVehicle.IsStoppedInDepot(vehicle)) AIVehicle.SellVehicle(vehicle);
			else if (!AIOrder.IsGotoDepotOrder(vehicle, AIOrder.ORDER_CURRENT)) AIVehicle.SendVehicleToDepot(vehicle);
		}
		foreach (station, _ in AIStationList(AIStation.STATION_AIRPORT)) {
			if (Lines.usingStation(station).len() > 0) continue;
			if (AIVehicleList_Station(station).Count() > 0) continue;
			Log.info("removing unused airport " + AIBaseStation.GetName(station));
			remove(station);
		}
	}
}
