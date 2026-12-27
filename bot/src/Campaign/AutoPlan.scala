package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import ProxyBwapi.Races.Protoss
import ProxyBwapi.UnitClasses.{UnitClass, UnitClasses}
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import bwapi.UnitType
import mjson.Json

import scala.collection.JavaConverters._

/** The plan the bot makes for itself when a mission gives it a base and there is no plan file.
  *
  * It is written in the words of a plan file: production, how many march, which enemy bases to clear first,
  * and what to do with units of another race. It is made once, when we first have a base. A plan file is used
  * as it is, unless it says "auto": true. Then what it leaves out is filled in here.
  */
object AutoPlan {
  private final val TileSize = 32 // pixels

  /** Adds to `plan` whatever it does not say yet.
    *
    * @param brief   what the map and its triggers tell (tools/maps/brief.py)
    * @param goals   the places the mission wants us to reach or clear
    * @param protect units that must not die
    */
  def fill(brief: Json, plan: Json, goals: Seq[Pixel], protect: FriendlyUnitInfo => Boolean): Unit = {
    val home = With.geography.home.center

    def set(key: String, value: => Any): Unit = if (!plan.has(key)) {
      val json = toJson(value)
      plan.set(key, json)
      With.logger.debug(f"CAMPAIGN plan of its own: $key = $json")
    }

    // "marchAt" is another way to say when the army leaves, and excludes these three
    if (!plan.has("marchAt")) {
      val enemyBuildings = brief.at("enemyBuildings").asJsonList.asScala.size
      set("army", Math.min(62, 28 + enemyBuildings * 6 / 10))
      set("retreat", plan.at("army").asInteger / 3)
      set("learn", 1.25)
    }
    set("waitAtHome", true)
    set("conquer", basesOnTheWay(brief, home, goals).map(coordinates))
    set("orders", orders(brief, home, protect))
    set("production", production)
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

    val terranBase = With.units.ours.exists(_.unitClass.bwapiType == UnitType.Terran_Command_Center)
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
