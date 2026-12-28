package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import ProxyBwapi.Races.{Protoss, Zerg}
import ProxyBwapi.UnitClasses.{UnitClass, UnitClasses}
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import bwapi.{TechType, UnitType, UpgradeType}
import mjson.Json

import scala.collection.JavaConverters._

/** The plan the bot makes for itself when a mission gives it a base and there is no plan file.
  *
  * It is written in the words of a plan file: production, how many march, which enemy bases to clear first, and what to
  * do with units of another race. It is made once, when we first have a base. A plan file is used as it is, unless it
  * says "auto": true. Then what it leaves out is filled in here.
  */
object AutoPlan {
  private final val TileSize = 32 // pixels

  /** Adds to `plan` whatever it does not say yet.
    *
    * @param brief   what the map and its triggers tell (tools/maps/brief.py)
    * @param goals   the places the mission wants us to reach or clear
    * @param protect units that must not die
    */
  def fill(
      brief: Json,
      plan: Json,
      goals: Seq[Pixel],
      protect: FriendlyUnitInfo => Boolean,
      hold: Boolean = false
  ): Unit = {
    val home = With.geography.home.center

    def set(key: String, value: => Any): Unit = if (!plan.has(key)) {
      val json = toJson(value)
      plan.set(key, json)
      With.logger.debug(f"CAMPAIGN plan of its own: $key = $json")
    }

    // "marchAt" is another way to say when the army leaves, and excludes these three
    if (!plan.has("marchAt")) {
      val enemyBuildings = brief.at("enemyBuildings").asJsonList.asScala.size
      // Counted in Zealots (CampaignGameplan.mass): 50 Zerg are a hundred Hydralisks, and the Drones need supply as
      // well
      set(
        "army",
        if (wings(brief, goals)) 28
        else if (With.self.isTerran && enemyBuildings == 0) 6
        else if (!With.self.isProtoss) Math.min(50, 22 + enemyBuildings / 2)
        else Math.min(62, 28 + enemyBuildings * 6 / 10)
      )
      set("retreat", plan.at("army").asInteger / 3)
      set("learn", 1.25)
    }
    set("waitAtHome", true)
    set("conquer", basesOnTheWay(brief, home, goals).map(coordinates))
    set("orders", orders(brief, home, protect))
    set(
      "production",
      if (With.self.isZerg) zerg(brief, goals)
      else if (With.self.isTerran) terran(brief, hold) else production
    )
    set("keepClear", gapsNearHome(home, goals).map(corners))
  }

  private def toJson(value: Any): Json = value match {
    case json: Json         => json
    case items: Iterable[_] => Json.make(items.map(toJson).toVector.asJava)
    case other              => Json.make(other.asInstanceOf[AnyRef])
  }

  private def coordinates(tile: Tile): Vector[Any] = Vector(tile.x, tile.y)

  /** The first and the last tile inside, as plan files write a box. */
  private def corners(box: TileRectangle): Vector[Int] =
    Vector(box.startInclusive.x, box.startInclusive.y, box.endExclusive.x - 1, box.endExclusive.y - 1)

  private def groundDistance(a: Pixel, b: Pixel): Double = a.walkableTile.groundPixels(b.walkableTile)

  /** Enemy bases that lie more or less on the way, in the order we pass them, without those at a goal itself.
    *
    * The goals are visited one after another, the nearest first, so the way to the second starts at the first
    * and not at home.
    */
  private def basesOnTheWay(brief: Json, home: Pixel, goals: Seq[Pixel]): Vector[Tile] = {
    val enemyBuildings = brief.at("enemyBuildings").asJsonList.asScala
      .map(_.at("tile"))
      .map(tile => Tile(tile.at(0).asInteger, tile.at(1).asInteger))
      .toVector
    // The brief lists the town halls of friends too. The enemy's have enemy buildings around them
    val enemyHalls = Goal.tiles(brief.at("halls"))
      .map(_.add(2, 1))
      .filter(hall => enemyBuildings.count(_.tileDistanceFast(hall) < 10) >= 2)

    def tour(from: Pixel, left: Seq[Pixel]): Vector[(Pixel, Pixel)] =
      if (left.isEmpty) Vector.empty
      else {
        val next = left.minBy(groundDistance(from, _))
        (from, next) +: tour(next, left.filterNot(_.pixelDistance(next) < TileSize * 8))
      }
    val legs = tour(home, goals)

    /** The first leg on which passing by this hall is a detour of less than 35%. */
    def legPast(hall: Pixel): Option[Int] = legs.indices.find(i => {
      val (from, to) = legs(i)
      groundDistance(from, hall) + groundDistance(hall, to) < 1.35 * groundDistance(from, to)
    })

    enemyHalls
      .filterNot(hall => goals.exists(_.pixelDistance(hall.center) < TileSize * 14))
      .filter(hall => groundDistance(home, hall.center) < TileSize * 1000)
      .flatMap(hall =>
        legPast(hall.center).map(leg => (leg, groundDistance(legs(leg)._1, hall.center), hall))
      )
      .sortBy { case (leg, distance, _) => (leg, distance) }
      .map { case (_, _, hall) => hall }
  }

  /** The gaps nearest to home that a big army must pass, each as a box in which we should build nothing. */
  private def gapsNearHome(home: Pixel, goals: Seq[Pixel]): Vector[TileRectangle] =
    goals
      .flatMap(goal => With.paths.zonePath(home.zone, goal.walkableTile.zone).toVector)
      .flatMap(_.steps.take(4).map(_.edge))
      .distinct
      .filter(_.pixelCenter.pixelDistance(home) < TileSize * 60)
      .map(edge => {
        val reach  = 3 + Math.min(4, (edge.radiusPixels / TileSize).toInt)
        val center = edge.pixelCenter.tile
        TileRectangle(center.subtract(reach, reach), center.add(reach + 1, reach + 1))
      })
      .toVector

  /** Standing orders (TacticOrders.scala) for flying heroes far from home and for units of another race. */
  private def orders(brief: Json, home: Pixel, protect: FriendlyUnitInfo => Boolean): Json =
    toJson(flightsHome(brief, home, protect) ++ alienOrders(protect))

  /** Flying units that must live but stand far from our base come home, around the enemy's anti-air. */
  private def flightsHome(brief: Json, home: Pixel, protect: FriendlyUnitInfo => Boolean): Vector[Json] = {
    val antiAir = brief.at("antiAir").asJsonList.asScala
      .map(gun => (Tile(gun.at(0).asInteger, gun.at(1).asInteger), gun.at(2).asInteger.intValue))
      .toVector
    val base = TileRectangle(home.tile.subtract(6, 6), home.tile.add(7, 7))
    With.units.ours
      .filter(unit => protect(unit) && unit.flying && unit.pixelDistanceCenter(home) > TileSize * 40)
      .toVector
      .flatMap(unit =>
        AirRoute.find(unit.pixel, home, antiAir, Some(base)).map(path => {
          val waypoints = path.indices.by(8).map(path) :+ path.last
          Json.`object`()
            .set("who", toJson(Vector(typeName(unit))))
            .set("route", toJson(waypoints.map(pixel => coordinates(pixel.tile))))
        })
      )
  }

  /** If we were given a base of another race: its fighters guard it, and SCVs work there and fortify it. */
  private def alienOrders(protect: FriendlyUnitInfo => Boolean): Vector[Json] = {
    val aliens = With.units.ours.filter(_.unitClass.race != With.self.raceInitial).toVector
    aliens.find(_.unitClass.isTownHall).toVector.flatMap(hall => {
      val fighters = aliens
        .filter(unit =>
          !unit.unitClass.isBuilding && !unit.unitClass.isWorker && !unit.flying && !protect(unit)
        )
        .map(typeName)
        .distinct
      val garrison =
        if (fighters.isEmpty) None
        else Some(Json.`object`().set("who", toJson(fighters)).set("garrison", true))

      val worker = hall.unitClass.bwapiType.getRace.getWorker
      val work   =
        if (worker != UnitType.Terran_SCV) None
        else Some(
          Json.`object`()
            .set("who", toJson(Vector(worker.toString)))
            .set("work", true)
            .set("build", toJson(terranBuildings(hall)))
        )
      garrison ++ work
    })
  }

  /** What the SCVs build: [building, x, y], and for some a fourth item, the building of ours that must exist
    * first.
    */
  private def terranBuildings(hall: FriendlyUnitInfo): Vector[Vector[Any]] = {
    val refinery = hall.base.toVector.flatMap(_.gas).headOption
      .map(_.tileTopLeft)
      .map(tile => Vector[Any]("Terran_Refinery", tile.x, tile.y, "Protoss_Gateway"))
    val minerals = hall.base
      .filter(_.minerals.nonEmpty)
      .map(base => Maff.centroid(base.minerals.map(_.pixel)))
      .getOrElse(hall.tileTopLeft.center)
    val awayFromMinerals = hall.pixel.project(minerals, -TileSize * 8).tile
    refinery.toVector ++ Vector(
      Vector[Any]("Terran_Supply_Depot", awayFromMinerals.x, awayFromMinerals.y),
      Vector[Any]("Terran_Bunker", awayFromMinerals.x, awayFromMinerals.y, "Protoss_Cybernetics_Core"),
      Vector[Any]("Terran_Missile_Turret", awayFromMinerals.x, awayFromMinerals.y)
    )
  }

  private def typeName(unit: FriendlyUnitInfo): String = unit.unitClass.bwapiType.toString

  /** One line of "steps" in Production.scala: have this many, in all or at each of our bases. */
  private case class Step(count: Int, what: String, eachBase: Boolean = false) {
    def toItems: Vector[Any] = if (eachBase) Vector(count, what, "each") else Vector(count, what)
  }

  /** The Zerg order of things: Drones, defence, Hydralisks and larvae by turns, then Lair and Hive tech, as far as
    * the mission allows. A number below 0 means so many at each base. Buildings use up Drones, so the Drone steps come
    * back after them.
    *
    * @param can    whether something may be made at all
    * @param levels how far an upgrade may go
    * @param flyers whether the enemy has flyers that shoot at the ground
    * @param wings  whether the army is to be of Mutalisks
    */
  def zergSteps(
      can: UnitType => Boolean,
      levels: UpgradeType => Int,
      flyers: Boolean,
      wings: Boolean = false
  ): Vector[(Int, String)] = {
    import UnitType._
    import UpgradeType._
    val hydras  = can(Zerg_Hydralisk)
    val fighter = if (hydras) Zerg_Hydralisk else Zerg_Zergling
    val spores  = if (flyers) -1 else 0

    // An army of Mutalisks: two Extractors and the Spire come before any other fighters than Zerglings
    def mutalisks = Vector[(Int, Any)](
      (5, Zerg_Drone),
      (2, Zerg_Hatchery),
      (9, Zerg_Drone),
      (1, Zerg_Spawning_Pool),
      (12, Zerg_Drone),
      (-1, Zerg_Sunken_Colony),
      (6, Zerg_Zergling),
      (1, Zerg_Extractor),
      (16, Zerg_Drone),
      (1, Zerg_Lair),
      (20, Zerg_Drone),
      (-2, Zerg_Sunken_Colony),
      (2, Zerg_Extractor),
      (1, Zerg_Spire),
      (24, Zerg_Drone),
      (3, Zerg_Hatchery),
      (8, Zerg_Mutalisk),
      (30, Zerg_Drone),
      (1, Zerg_Flyer_Attacks),
      (14, Zerg_Mutalisk),
      (1, Zerg_Flyer_Carapace),
      (3, Zerg_Extractor),
      (22, Zerg_Mutalisk),
      (36, Zerg_Drone),
      (2, Zerg_Flyer_Attacks),
      (spores, Zerg_Spore_Colony),
      (2, Zerg_Flyer_Carapace),
      (45, Zerg_Drone)
    )

    // One town hall gives a larva every 14 seconds, and missions start with a handful of Drones: larvae run short
    // before minerals do
    def ground = Vector[(Int, Any)](
      (5, Zerg_Drone),
      (2, Zerg_Hatchery),
      (9, Zerg_Drone),
      (1, Zerg_Spawning_Pool),
      (12, Zerg_Drone),
      (-1, Zerg_Sunken_Colony),
      (6, Zerg_Zergling),
      (1, Zerg_Extractor),
      (1, Zerg_Hydralisk_Den),
      (16, Zerg_Drone),
      (8, fighter),
      (3, Zerg_Hatchery),
      (20, Zerg_Drone),
      (-2, Zerg_Sunken_Colony),
      (1, Muscular_Augments),
      (16, fighter),
      (1, Grooved_Spines),
      (24, Zerg_Drone),
      (2, Zerg_Extractor),
      (1, Metabolic_Boost),
      (1, Zerg_Evolution_Chamber),
      (spores, Zerg_Spore_Colony),
      (28, fighter),
      (1, Zerg_Missile_Attacks),
      (30, Zerg_Drone),
      (1, Zerg_Lair),
      (1, Pneumatized_Carapace),
      (4, Zerg_Hatchery),
      (1, Zerg_Carapace),
      (40, fighter),
      (36, Zerg_Drone),
      (3, Zerg_Extractor),
      (1, Zerg_Spire),
      (8, Zerg_Mutalisk),
      (2, Zerg_Missile_Attacks),
      (2, Zerg_Carapace),
      (5, Zerg_Hatchery),
      (45, Zerg_Drone),
      (1, Zerg_Queens_Nest),
      (1, Zerg_Hive),
      (3, Zerg_Missile_Attacks),
      (3, Zerg_Carapace),
      (1, Zerg_Ultralisk_Cavern),
      (4, Zerg_Ultralisk),
      (1, Anabolic_Synthesis),
      (1, Chitinous_Plating)
    )

    // No buildings that lead only to what the mission forbids
    def useful(building: UnitType): Boolean = building match {
      case Zerg_Hydralisk_Den                                   => hydras
      case Zerg_Spire                                           => can(Zerg_Mutalisk)
      case Zerg_Queens_Nest | Zerg_Hive | Zerg_Ultralisk_Cavern => can(Zerg_Ultralisk)
      case _                                                    => true
    }

    (if (wings) mutalisks else ground)
      .filter(_._1 != 0)
      .filter { case (count, what) =>
        what match {
          case unit: UnitType       => can(unit) && useful(unit)
          case upgrade: UpgradeType =>
            lazy val needed = upgrade.whatsRequired(count)
            levels(upgrade) >= count &&
            can(upgrade.whatUpgrades) &&
            useful(upgrade.whatUpgrades) &&
            (needed == UnitType.None || can(needed) && useful(needed))
        }
      }
      .map { case (count, what) => (count, what.toString) }
  }

  /** The units asleep on the map, as the brief lists them: [x, y, unit type id]. */
  private def sleepers(brief: Json): Vector[Int] = Option(brief.at("sleepers"))
    .filter(_.isArray)
    .map(_.asJsonList.asScala.map(_.at(2).asInteger.intValue).toVector)
    .getOrElse(Vector.empty)

  /** Whether Mutalisks do better than Hydralisks: no way on foot to any goal (gas for one Mutalisk makes four
    * Hydralisks), or many Siege Tanks, which kill whatever walks and cannot shoot upwards.
    */
  private def wings(brief: Json, goals: Seq[Pixel]): Boolean = {
    def overWater =
      goals.nonEmpty && goals.forall(groundDistance(With.geography.home.center, _) >= TileSize * 1000)
    def tanks = Seq(UnitType.Terran_Siege_Tank_Siege_Mode, UnitType.Terran_Siege_Tank_Tank_Mode).map(_.id)

    With.self.isZerg &&
    Campaign.canMake(Zerg.Mutalisk) &&
    (overWater || sleepers(brief).count(tanks.contains) >= 6)
  }

  private def zerg(brief: Json, goals: Seq[Pixel]): Json = {
    def can(unit: UnitType): Boolean = Campaign.canMake(UnitClasses.get(unit))

    val flyers = sleepers(brief).exists(id =>
      UnitType.values.find(_.id == id).exists(unit => unit.isFlyer && unit.groundWeapon.damageAmount > 0)
    )
    val fly   = wings(brief, goals)
    val steps = zergSteps(can, With.game.self.getMaxUpgradeLevel(_), flyers, fly)

    // [unit, most], the most wanted first
    val army =
      if (fly) Vector(UnitType.Zerg_Mutalisk -> 200, UnitType.Zerg_Zergling -> 12)
      else
        Vector(
          UnitType.Zerg_Ultralisk -> 8,
          UnitType.Zerg_Mutalisk  -> 12,
          UnitType.Zerg_Hydralisk -> 200,
          UnitType.Zerg_Zergling  -> (if (can(UnitType.Zerg_Hydralisk)) 60 else 200)
        ).filter { case (unit, _) => can(unit) }

    Json.`object`()
      .set("probes", 45)
      .set("expand", true)
      .set(
        "steps",
        toJson(steps.map { case (count, what) => Step(Math.abs(count), what, count < 0).toItems })
      )
      .set("army", toJson(army.map { case (unit, most) => Vector[Any](unit.toString, most) }))
  }

  /** The Terran order of things: Marines and a Bunker, then Siege Tanks and Goliaths with Marines before them, as far
    * as the mission allows. Without a Factory's units it stays with infantry and its upgrades. Only what the original
    * campaign has: no Medics, Valkyries or Charon Boosters. A number below 0 means so many at each base.
    */
  def terranSteps(
      can: UnitType => Boolean,
      levels: UpgradeType => Int,
      tech: TechType => Boolean,
      flyers: Boolean,
      hold: Boolean = false
  ): Vector[(Int, String)] = {
    import TechType.{Stim_Packs, Tank_Siege_Mode}
    import UnitType._
    import UpgradeType._
    val tanks = can(Terran_Siege_Tank_Tank_Mode)
    val gols  = can(Terran_Goliath)
    val mech  = tanks || gols
    val air   = can(Terran_Battlecruiser)
    val steps = Vector[(Int, Any)](
      (9, Terran_SCV),
      (1, Terran_Barracks),
      (4, Terran_Marine),
      (-1, Terran_Bunker),
      (14, Terran_SCV),
      (1, Terran_Refinery),
      (8, Terran_Marine)
    ) ++
      (if (mech) Vector[(Int, Any)](
         (1, Terran_Factory),
         (18, Terran_SCV),
         (1, Terran_Machine_Shop),
         (2, Terran_Siege_Tank_Tank_Mode),
         (1, Tank_Siege_Mode),
         (12, Terran_Marine),
         (1, Terran_Engineering_Bay),
         (-1, Terran_Missile_Turret),
         (2, Terran_Factory),
         (4, Terran_Siege_Tank_Tank_Mode),
         (1, Terran_Academy),
         (1, Terran_Comsat_Station),
         (1, Terran_Armory),
         (4, Terran_Goliath),
         (2, Terran_Refinery),
         (1, U_238_Shells),
         (-2, Terran_Bunker),
         (1, Terran_Vehicle_Weapons),
         (2, Terran_Machine_Shop),
         (3, Terran_Factory),
         (8, Terran_Siege_Tank_Tank_Mode),
         (10, Terran_Goliath),
         (if (flyers) -3 else 0, Terran_Missile_Turret),
         (1, Terran_Vehicle_Plating),
         (5, Terran_Factory),
         (1, Terran_Starport),
         (1, Terran_Science_Facility),
         (1, Terran_Control_Tower),
         (1, Terran_Science_Vessel),
         (3, Terran_Refinery),
         (2, Terran_Vehicle_Weapons),
         (2, Terran_Vehicle_Plating),
         (2, Terran_Barracks)
       )
       else Vector[(Int, Any)](
         (2, Terran_Barracks),
         (18, Terran_SCV),
         (1, Terran_Academy),
         (1, U_238_Shells),
         (3, Terran_Barracks),
         (12, Terran_Marine),
         (1, Terran_Engineering_Bay),
         (1, Terran_Comsat_Station),
         (-1, Terran_Missile_Turret),
         (-2, Terran_Bunker),
         (4, Terran_Barracks),
         (1, Terran_Infantry_Weapons),
         (1, Stim_Packs),
         (24, Terran_Marine),
         (6, Terran_Barracks),
         (1, Terran_Infantry_Armor),
         (if (flyers) -3 else 0, Terran_Missile_Turret),
         (2, Terran_Infantry_Weapons),
         (2, Terran_Infantry_Armor),
         (8, Terran_Barracks)
       )) ++
      (if (hold) Vector[(Int, Any)](
         (-4, Terran_Bunker),
         (if (flyers) -5 else 0, Terran_Missile_Turret),
         (-6, Terran_Bunker),
         (if (flyers) -8 else 0, Terran_Missile_Turret)
       )
       else Vector.empty)
    // No buildings that lead only to what the mission forbids
    def useful(b: UnitType): Boolean = b match {
      case Terran_Machine_Shop                                              => tanks
      case Terran_Armory                                                    => mech
      case Terran_Starport | Terran_Science_Facility | Terran_Control_Tower => can(Terran_Science_Vessel) ||
        air
      case Terran_Refinery => mech || can(Terran_Academy) || can(Terran_Engineering_Bay)
      case _               => true
    }
    steps.filter(_._1 != 0).filter { case (n, what) =>
      what match {
        case u: UnitType => can(u) && useful(u)
        case t: TechType => tech(t) && can(t.whatResearches) && useful(t.whatResearches)
        // Without a Science Facility weapons and armour stop at the first level
        case u: UpgradeType => levels(u) >= n && can(u.whatUpgrades) && useful(u.whatUpgrades) &&
          (u.whatsRequired(n) == UnitType.None || can(u.whatsRequired(n)) && useful(u.whatsRequired(n)))
      }
    }.map(s => (s._1, s._2.toString))
  }

  private def terran(brief: Json, hold: Boolean): Json = {
    def can(u: UnitType): Boolean = Campaign.canMake(UnitClasses.get(u))
    val flyers = Option(brief.at("sleepers")).filter(_.isArray).exists(_.asJsonList.asScala.exists(s =>
      UnitType.values.find(_.id == s.at(2).asInteger.intValue).exists(t =>
        t.isFlyer && t.groundWeapon.damageAmount > 0
      )
    ))
    val mech = can(UnitType.Terran_Goliath) || can(UnitType.Terran_Siege_Tank_Tank_Mode)
    val army = Vector(
      (UnitType.Terran_Science_Vessel, 2),
      (UnitType.Terran_Siege_Tank_Tank_Mode, 16),
      (UnitType.Terran_Goliath, 200),
      (UnitType.Terran_Firebat, 8),
      (UnitType.Terran_Marine, if (mech) 40 else 200)
    ).filter(a => can(a._1))
    Json.`object`()
      .set("probes", Integer.valueOf(50))
      .set("expand", true.asInstanceOf[AnyRef])
      .set(
        "steps",
        toJson(
          terranSteps(
            can,
            With.game.self.getMaxUpgradeLevel(_),
            With.game.self.isResearchAvailable(_),
            flyers,
            hold
          ).map { case (count, what) =>
            if (count < 0) Vector[Any](-count, what, "each") else Vector[Any](count, what)
          }
        )
      )
      .set("army", toJson(army.map { case (unit, most) => Vector[Any](unit.toString, most) }))
  }

  /** Cannons first, then army and tech by turns, as far as the mission and the limits allow.
    * MissionPlanner.expand decides on new bases.
    */
  private def production: Json = {
    val dragoons  = Campaign.canMake(Protoss.Dragoon)
    val zealots   = Campaign.canMake(Protoss.Zealot)
    val templar   = Campaign.canMake(Protoss.HighTemplar)
    val observers = Campaign.canMake(Protoss.Observer)
    val citadel   = Campaign.canMake(Protoss.CitadelOfAdun)
    val forge     = Campaign.canMake(Protoss.Forge)
    val legs      = zealots && citadel

    // Limits may forbid both Dragoons and Zealots. Then the army is of whatever else can be made,
    // the cheapest first
    val substitute: Option[UnitClass] =
      if (dragoons || zealots) None
      else
        Vector(Protoss.DarkTemplar, Protoss.Scout, Protoss.Reaver, Protoss.Carrier).find(Campaign.canMake(_))
    val fighter = substitute
      .map(_.bwapiType.toString)
      .getOrElse(if (dragoons) "Protoss_Dragoon" else "Protoss_Zealot")
    val substituteTech = substitute.toVector.flatMap(unit =>
      buildingsFor(unit.bwapiType).map(building => Step(1, building.toString))
        :+ Step(3, unit.bwapiType.whatBuilds.getKey.toString)
    )

    val steps = Vector(
      Step(1, "Protoss_Gateway"),
      Step(1, "Protoss_Assimilator"),
      Step(1, "Protoss_Cybernetics_Core")
    ) ++ substituteTech ++ Vector(
      Step(6, fighter),
      Step(1, "Protoss_Forge"),
      Step(2, "Protoss_Photon_Cannon", eachBase = true),
      Step(1, "Singularity_Charge"),
      Step(3, "Protoss_Gateway"),
      Step(10, fighter),
      Step(2, "Protoss_Assimilator"),
      Step(1, "Protoss_Ground_Weapons"),
      Step(5, "Protoss_Gateway"),
      Step(3, "Protoss_Photon_Cannon", eachBase = true),
      Step(16, fighter),
      Step(1, "Protoss_Citadel_of_Adun"),
      Step(1, "Leg_Enhancements"),
      Step(8, "Protoss_Gateway"),
      Step(24, fighter),
      Step(1, "Protoss_Robotics_Facility"),
      Step(1, "Protoss_Observatory"),
      Step(2, "Protoss_Observer"),
      Step(3, "Protoss_Assimilator"),
      Step(1, "Protoss_Templar_Archives"),
      Step(1, "Psionic_Storm"),
      Step(3, "Protoss_Ground_Weapons"),
      Step(2, "Protoss_Forge"),
      Step(3, "Protoss_Ground_Armor"),
      Step(12, "Protoss_Gateway"),
      Step(40, fighter),
      Step(16, "Protoss_Gateway")
    )

    /** Whether we can make it, and it leads to something the limits let us use. */
    def worthwhile(what: String): Boolean = {
      lazy val allowed = Campaign.canMake(UnitClasses.get(UnitType.valueOf(what)))
      what match {
        case "Singularity_Charge"                              => dragoons
        case "Leg_Enhancements"                                => legs
        case "Psionic_Storm"                                   => templar
        case "Protoss_Ground_Weapons" | "Protoss_Ground_Armor" => forge
        // Weapons need gas too
        case "Protoss_Assimilator" => dragoons || substitute.isDefined || citadel || forge
        case building if substituteTech.exists(_.what == building) => true
        case "Protoss_Cybernetics_Core" => (dragoons || legs || templar || observers) && allowed
        case "Protoss_Citadel_of_Adun"  => (legs || templar) && allowed
        case "Protoss_Templar_Archives" =>
          (templar || !dragoons && Campaign.canMake(Protoss.DarkTemplar)) && allowed
        case "Protoss_Robotics_Facility" | "Protoss_Observatory" => observers && allowed
        case _                                                   => allowed
      }
    }

    // [unit, most], the most wanted first
    val army = Vector(
      if (templar) Some("Protoss_High_Templar" -> 6) else None,
      // Without Dragoons nothing else would spend the gas
      if (zealots && !dragoons && Campaign.canMake(Protoss.DarkTemplar)) Some("Protoss_Dark_Templar" -> 16)
      else None,
      if (dragoons) Some("Protoss_Dragoon" -> (if (zealots) 46 else 200)) else None,
      if (zealots) Some("Protoss_Zealot" -> 200) else None,
      substitute.map(_.bwapiType.toString -> 200)
    ).flatten

    val terranBase = !With.self.isTerran &&
      With.units.ours.exists(_.unitClass.bwapiType == UnitType.Terran_Command_Center)
    Json.`object`()
      .set("probes", 60)
      .set("scvs", if (terranBase) 32 else 0)
      .set("expand", true)
      .set("steps", toJson(steps.filter(step => worthwhile(step.what)).map(_.toItems)))
      .set("army", toJson(army.map { case (unit, most) => Vector[Any](unit, most) }))
  }

  /** The buildings a unit needs, without town halls, in the order they must be built. */
  private def buildingsFor(unit: UnitType): Vector[UnitType] = {
    val required = unit.requiredUnits.keySet.toArray(Array.empty[UnitType]).toVector
    (unit.whatBuilds.getKey +: required).distinct
      .filter(needed => needed.isBuilding && !needed.isResourceDepot)
      .flatMap(needed => buildingsFor(needed) :+ needed)
      .distinct
  }
}
