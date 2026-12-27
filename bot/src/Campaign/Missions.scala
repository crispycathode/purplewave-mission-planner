package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import ProxyBwapi.Races.Protoss
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Production.ProduceBuilding
import Utilities.UnitFilters.{IsBuilding, IsWarrior, IsWorker}
import bwapi.UnitType
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** One thing the mission wants, read from its own victory trigger by tools/maps/brief.py. */
case class Goal(json: Json) {

  /** "destroy", "bring" or "rescue". */
  val kind: String = json.at("type").asString
  val unit: Json   = json.at("unit")

  /** How many of them. */
  val n: Int              = Option(json.at("n")).map(_.asInteger).getOrElse(1)
  val tiles: Vector[Tile] = Goal.tiles(json.at("tiles"))

  /** The place where it must happen, if there is one: [x0, y0, x1, y1] in tiles. */
  val box: Option[Vector[Int]] = Option(json.at("box"))
    .filter(_.isArray)
    .map(_.asJsonList.asScala.map(_.asInteger).toVector)

  /** Whose units they are. Several enemies can own the same kind of building when only one of them matters. */
  private val players: Vector[Int] = Option(json.at("players"))
    .filter(_.isArray)
    .map(_.asJsonList.asScala.map(_.asInteger.intValue).toVector)
    .getOrElse(Vector.empty)

  def owned(unit: UnitInfo): Boolean = players.isEmpty || players.contains(unit.player.id)

  lazy val center: Pixel = box
    .map(b => Tile((b(0) + b(2)) / 2, (b(1) + b(3)) / 2).center)
    .getOrElse(tiles.head.center)

  /** The places where it can be done. */
  def places: Iterable[Pixel] = if (tiles.nonEmpty) tiles.map(_.center) else box.map(_ => center)

  /** Whether a unit is of the kind meant: a number is one kind of unit; otherwise it is one of the game's groups, as
    * tools/maps/brief.py names them.
    */
  def matches(other: UnitInfo): Boolean =
    if (unit.isNumber) other.unitClass.id == unit.asInteger
    else unit.asString match {
      case "buildings" => IsBuilding(other)
      case "men"       => !other.unitClass.isBuilding
      case "factories" => other.unitClass.isBuilding && other.unitClass.bwapiType.canProduce
      case _           => true
    }
}

object Goal {

  /** [[x, y], ...], or nothing if there is no such list. */
  def tiles(json: Json): Vector[Tile] = Option(json)
    .filter(_.isArray)
    .map(_.asJsonList.asScala.map(tile => Tile(tile.at(0).asInteger, tile.at(1).asInteger)).toVector)
    .getOrElse(Vector.empty)
}

/** Plays any mission from its brief (tools/maps/brief.py), which holds the map's own goals, heroes and places:
  *  1. with no base, walk to the nearest base we can be given;
  *  2. with a base, build an army from what the mission and the limits allow;
  *  3. destroy what must be destroyed, nearest first;
  *  4. escort units that must be brought somewhere, or go to units that must be rescued.
  */
class MissionPlanner(brief: Json, given: Option[Json] = None) extends CampaignGameplan {

  /** The plan file, or one of our own (AutoPlan.scala) if there is none or it says "auto". */
  private var plan: Option[Json] = given
  private val auto: Boolean      = given.exists(_.has("auto"))
  private var planning: Boolean  = auto

  /** A whole number that the plan may hold. */
  private def number(name: String): Option[Int] =
    plan.flatMap(p => Option(p.at(name))).map(_.asInteger.intValue)

  // What plans/<mission>.json may ask for. New options are read here or in the class that carries them out.
  private val run: Option[Run]          = plan.flatMap(Run.read)
  private val holdScreen: Boolean       = plan.exists(_.has("holdScreen"))
  private val escortAtOnce: Boolean     = plan.exists(_.has("escortAtOnce"))
  private val escortRoute: Vector[Tile] =
    plan.map(p => Goal.tiles(p.at("escortRoute"))).getOrElse(Vector.empty)
  private val raids: Vector[Raid]      = plan.map(Raid.read).getOrElse(Vector.empty)
  private val clearFirst: Vector[Tile] = plan.map(p => Goal.tiles(p.at("clearFirst"))).getOrElse(Vector.empty)
  private def marchAt: Option[Int]     = number("marchAt")

  /** Below this no army sets out, not even one that has stopped growing. */
  private def neverBelow: Int = number("neverBelow").getOrElse(35)

  /** So many Cannons at each base, and weapons, asked for before the army. */
  private def cannons: Int = number("cannons").getOrElse(0)

  /** The waiting army stays by our bases. */
  private def waitAtHome: Boolean = plan.exists(_.has("waitAtHome"))

  // What the brief says of the mission
  private val protect: Set[Int] = brief.at("protect").asJsonList.asScala.map(_.asInteger.intValue).toSet
  private val rescueBases: Vector[Tile]        = Goal.tiles(brief.at("rescueBases"))
  private val rescueUnits: Vector[(Int, Tile)] = brief
    .at("rescue")
    .asJsonList
    .asScala
    .map(friend =>
      (
        friend.at("unit").asInteger.intValue,
        Tile(friend.at("tile").at(0).asInteger, friend.at("tile").at(1).asInteger)
      )
    )
    .toVector

  /** The ways to win, each a list of goals that must all be met. */
  private val plans: Vector[Vector[Goal]] =
    brief.at("plans").asJsonList.asScala.map(_.asJsonList.asScala.map(Goal(_)).toVector).toVector

  private var escorting: Vector[(Goal, Vector[FriendlyUnitInfo])] = Vector.empty
  private def escorted(unit: FriendlyUnitInfo): Boolean           = escorting.exists(_._2.contains(unit))
  private var orders: Vector[StandingOrder]                       = StandingOrder.read(plan)
  private var production: Option[Production]                      = Production.read(plan)
  private def ordered(unit: FriendlyUnitInfo): Boolean            = orders.exists(_.takes(unit))
  private def precious(unit: FriendlyUnitInfo): Boolean           = protect.contains(unit.unitClass.id)

  /** Heroes who must live stay out of fights, unless they are all we have. Escorted units follow their own orders. */
  override def keepOut(unit: FriendlyUnitInfo): Boolean =
    !unit.unitClass.isWorker && !unit.unitClass.isBuilding &&
      overseas.exists(goal => Protoss.Shuttle(unit) || !connected(unit.pixel, goal)) ||
      Raid.takes(unit) || escorted(unit) || ordered(unit) || running.exists(_.takes(unit)) ||
      (precious(unit) && (haveBase || With.units.ours.exists(u => IsWarrior(u) && !precious(u))))

  private val visited = new mutable.HashSet[Pixel]

  /** Where to go next to be given a base: we call on each place in turn, the nearest first. */
  private def rescuePoint: Option[Pixel] = {
    val bases = rescueBases.map(_.center)
    // Friends standing nearest the base are the ones whose rescue hands it over; the base itself also counts
    val spots = rescueUnits
      .map(_._2.center)
      .filter(spot => bases.isEmpty || bases.exists(_.pixelDistance(spot) < 32 * 40)) ++ bases
    // Friends and their base can belong to different players, so call on each spot in turn
    visited ++= spots.filter(spot => army.exists(_.pixelDistanceCenter(spot) < 96))
    if (spots.forall(visited.contains)) visited.clear()
    Maff.minBy(spots.filterNot(visited.contains))(armyCenter.groundPixels)
  }

  /** Places where arriving opens a door elsewhere or brings us units. Visited before the goal, nearest first. */
  private val stops = new mutable.HashSet[TileRectangle] ++
    brief
      .at("stops")
      .asJsonList
      .asScala
      .map(_.asJsonList.asScala.map(_.asInteger.intValue).toVector)
      .map(b => TileRectangle(Tile(b(0), b(1)), Tile(b(2) + 1, b(3) + 1)))
  private def nextStop: Option[Pixel] = {
    stops --= stops.filter(stop =>
      With.units.ours.exists(u => !u.unitClass.isBuilding && stop.contains(u.tile))
    )
    Maff.minBy(stops.map(_.center).filter(reachable))(armyCenter.groundPixels)
  }

  /** Whether one can walk from here to there. */
  private def connected(from: Pixel, to: Pixel): Boolean =
    from.walkableTile.groundPixels(to.walkableTile) < 32 * 1000
  private def reachable(to: Pixel): Boolean = connected(armyCenter, to)

  /** Where we must go when no path leads there from our base. Shuttles carry an army to a quiet landing place nearby,
    * it clears the way on foot, and whoever has to be brought follows by the same route.
    */
  private var overseas: Option[Pixel]      = None
  private var route: Option[Vector[Pixel]] = None

  /** Enemy guns that shoot at the sky, as the mission places them, each with its range. */
  private val guns: Vector[(Tile, Int)] = brief
    .at("antiAir")
    .asJsonList
    .asScala
    .map(_.asJsonList.asScala.map(_.asInteger.intValue))
    .map(gun => (Tile(gun(0), gun(1)), gun(2)))
    .toVector
  private def crossWater(): Unit = {
    val goal     = overseas.get
    val fighters = With.units.ours.filter(u => IsWarrior(u) && u.complete && !precious(u)).toVector
    val waiting  = fighters.filter(u => !escorted(u) && !connected(u.pixel, goal))
    val ashore   = army.size
    // If only a few people are wanted there, and one Shuttle holds them all, fly them straight in
    val everyone = escorting.flatMap(_._2)
    val people   = everyone.filterNot(u => !u.loaded && connected(u.pixel, goal))
    val shuttle  = With.units.ours.find(u => Protoss.Shuttle(u) && u.complete)
    if (
      everyone.nonEmpty && escorting.forall(e => e._2.size >= e._1.n) && plans.head.forall(_.kind == "bring")
      && everyone.map(_.unitClass.spaceRequired).sum <= Protoss.Shuttle.spaceProvided
    ) {
      val box     = escorting.head._1.box.get
      val landing = TileRectangle(Tile(box(0), box(1)), Tile(box(2), box(3)))
      if (direct.isEmpty && shuttle.isDefined) {
        // Stay a tile inside the place, and off its edge
        direct = AirRoute.find(With.geography.home.center.project(armyHome, 96), goal, guns, Some(landing))
      }
      if (direct.isDefined) {
        if (Campaign.canMake(Protoss.Shuttle)) get(1, Protoss.RoboticsFacility)
        pump(Protoss.Shuttle, 5)
        gatewayArmy(4)
        if (army.nonEmpty) goTo(goal, boldness = 2.0)
        // Whoever has been set down there walks the last steps: the Shuttle must not pick them up again under fire
        With.blackboard.airlift.set(direct.map(Airlift(
          people.filterNot(u => !u.loaded && landing.expand(6, 6).contains(u.tile)),
          _,
          decoys = 4,
          zone = Some(landing),
          guards =
            fighters.filter(u => !escorted(u) && !connected(u.pixel, goal)).sortBy(_.unitClass.spaceRequired)
        )))
        status("Flying straight in")
        return
      }
    }
    if (Campaign.canMake(Protoss.Shuttle)) get(1, Protoss.RoboticsFacility)
    pump(Protoss.Shuttle, 3)
    gatewayArmy(6)
    if (route.isEmpty && With.units.ours.exists(u => Protoss.Shuttle(u) && u.complete))
      route = AirRoute.find(With.geography.home.center.project(armyHome, 96), goal, guns)
    marching = if (marching) ashore >= 6 else ashore >= 20
    val won    = ashore >= 6 && army.count(_.pixelDistanceCenter(goal) < 32 * 12) * 2 >= ashore
    val guests =
      if (won || cleared) escorting.flatMap(_._2).filterNot(u => connected(u.pixel, goal)) else Vector.empty
    cleared ||= won
    // Nobody leaves until there are enough to hold the landing place
    if (waiting.size >= 12 || ashore > 0) lifting = true
    if (lifting) route.foreach(way => With.blackboard.airlift.set(Some(Airlift(guests ++ waiting, way))))
    status(f"Airlift: $ashore ashore, ${waiting.size} waiting")
    if (ashore > 0) route.foreach(way => goTo(if (marching) goal else way.last, boldness = 1.5))
  }
  private var direct: Option[Vector[Pixel]] = None
  private var lifting                       = false
  private var cleared                       = false
  private def armyHome: Pixel               = Maff
    .minBy(
      With.units.ours.filter(u => IsWarrior(u)).map(_.pixel)
    )(_.pixelDistance(With.geography.home.center))
    .getOrElse(With.geography.home.center)

  /** Buildings to destroy that are no longer there. */
  private val gone = new mutable.HashSet[Tile]

  /** From "conquer" in the plan: places of enemy bases to destroy, one after another, before the goal itself. "army" is
    * the size, in units, at which the army sets out for each; it comes home to grow again below "retreat".
    */
  private var conquer: Vector[Tile] = Goal.tiles(plan.map(_.at("conquer")).orNull)
  private def muster: Option[Int]   = number("army")
  private def retreat: Int          = number("retreat").getOrElse(20)
  private val conquered             = new mutable.HashSet[Tile]

  /** A building that keeps a place the enemy's. Not one that shoots only at the sky: it does a ground army no harm, and
    * it may stand on a ledge the army cannot reach or see. In one game sixty units waited four minutes for one Spore
    * Colony like that.
    */
  private def stands(unit: UnitInfo, place: Tile, tiles: Int): Boolean =
    IsBuilding(unit) && !unit.flying && unit.likelyStillThere &&
      unit.pixelDistanceCenter(place.center) < 32 * tiles &&
      (unit.unitClass.attacksGround || !unit.unitClass.attacksAir) &&
      // Up on a cliff nearby it belongs to another base
      unit.pixel.walkableTile.groundPixels(place.walkableTile) < 32 * 2 * tiles

  /** Where to attack for the next base to conquer; one is done when the army stands there and sees no building. */
  private def nextConquest: Option[Pixel] = {
    val next = conquer.find(place => !conquered.contains(place))
    next.foreach(place =>
      if (
        army.count(_.pixelDistanceCenter(place.center) < 32 * 14) >= 5
        && (place.visible || With.framesSince(place.lastSeen) < 240)
        && !With.units.enemy.exists(stands(_, place, 13))
      ) {
        conquered += place
        With.logger.debug(f"CAMPAIGN conquered $place with ${army.size} left")
        // Home to grow only after real losses: with nearly all left, the walk home and back costs more than the few
        // missing
        if (army.size < needed * 2 / 3) {
          marching = false
          biggest = army.size
          grownAt = With.frame
        }
      }
    )
    // While the army is only growing, its nearest building counts
    next.map(place =>
      Maff
        .minBy(With.units.enemy.filter(stands(_, place, 13)).map(_.pixel))(armyCenter.groundPixels)
        .getOrElse(place.center)
    )
  }

  /** Where to go for a goal, if we know. */
  private def goalPixel(goal: Goal): Option[Pixel] = goal.kind match {
    case "destroy" =>
      val known = With.units.enemy
        .filter(u => goal.matches(u) && goal.owned(u) && u.likelyStillThere)
        .map(_.pixel)
        .toVector
      // Losing sight of a building is not destroying it. Its place stays a target until we stand there and find
      // nothing.
      goal.tiles
        .filterNot(gone.contains)
        .foreach(tile =>
          if (
            tile.visible && army.exists(_.pixelDistanceCenter(tile.center) < 32 * 5)
            && !known.exists(_.pixelDistance(tile.center) < 32 * 4)
          ) gone += tile
        )
      Maff
        .minBy(known ++ goal.tiles.filterNot(gone.contains).map(_.center))(armyCenter.groundPixels)
        .orElse(Some(nextTarget()))
    case "bring" =>
      // Someone we do not have yet must be found first
      if (escorting.exists(e => e._1 == goal && e._2.size >= goal.n)) Some(goal.center)
      else Maff.minBy(
        rescueUnits
          .filter(friend => goal.unit.isNumber && friend._1 == goal.unit.asInteger.intValue)
          .map(_._2.center)
      )(armyCenter.groundPixels)
    case "rescue" => Maff.minBy(goal.tiles.map(_.center))(armyCenter.groundPixels)
    case _        => None
  }

  /** Of the ways to win, the shortest in all, chosen once: an army that changes its mind wins none of them. */
  private lazy val chosen: Vector[Vector[Goal]] = {
    val from                                = if (haveBase) With.geography.home.center else armyCenter
    def length(goals: Vector[Goal]): Double = goals.flatMap(_.places).map(from.groundPixels).sum
    Maff.minBy(plans)(length).toVector
  }

  /** Where someone must stand while something there dies, the pair is finished once both have been seen. */
  private val finished                                          = new mutable.HashSet[Goal]
  private def inside(unit: UnitInfo, box: Vector[Int]): Boolean =
    unit.tile.x >= box(0) && unit.tile.x < box(2) && unit.tile.y >= box(1) && unit.tile.y < box(3)

  /** What must be destroyed in the same place. */
  private def twin(goal: Goal): Option[Goal] =
    plans.flatten.find(other => other.kind == "destroy" && other.box.isDefined && other.box == goal.box)
  private val clearSince       = new mutable.HashMap[Goal, Int]
  private val deaths           = new mutable.HashMap[Goal, Int]
  private def crossOff(): Unit = for (goal <- chosen.flatten if goal.kind == "bring"; target <- twin(goal))
    if (Raid.won.contains(goal.box.get)) {
      finished += goal
      finished += target
    } else {
      // Some targets come back to life until the right person watches them die. A strong army kills each one within
      // moments, so a glance shows nothing there: only when no more of them die is it over.
      val died = With.units.dead.count(u => target.matches(u) && inside(u, goal.box.get))
      val back =
        With.units.enemy.exists(u => target.matches(u) && u.alive && u.visible && inside(u, goal.box.get))
      val fresh = died != deaths.getOrElse(goal, 0)
      deaths(goal) = died
      if (finished.contains(goal)) {
        if (fresh || back) {
          finished -= goal
          finished -= target
          clearSince(goal) = With.frame
          With.logger.debug(f"CAMPAIGN not finished after all with ${goal.center.tile}: $died died there")
        }
      } else {
        val there =
          escorting.exists(e => e._1 == goal && e._2.size >= goal.n && e._2.forall(inside(_, goal.box.get)))
        if (fresh || back || !there || died == 0 || !target.tiles.forall(_.visible))
          clearSince(goal) = With.frame
        else if (With.framesSince(clearSince.getOrElseUpdate(goal, With.frame)) > 120) {
          finished += goal
          finished += target
          With.logger.debug(f"CAMPAIGN finished with ${goal.center.tile}")
        }
      }
    }
  private def open: Vector[Vector[Goal]] = chosen.map(_.filterNot(finished.contains))

  /** The goal the army is going to now. */
  private var heading: Option[Pixel] = None
  private def destination: Pixel     = placeToClear.getOrElse(goalPlace)

  /** Enemy places to take before the goals, in order. One is done when the army stands there and sees no building. */
  private val toClear                     = mutable.Queue(clearFirst: _*)
  private def placeToClear: Option[Pixel] = {
    while (
      toClear.headOption.exists(place =>
        army.count(_.pixelDistanceCenter(place.center) < 32 * 7) >= 6 &&
          !With.units.enemy.exists(stands(_, place, 8))
      )
    )
      With.logger.debug(f"CAMPAIGN cleared ${toClear.dequeue()}")
    toClear.headOption.map(_.center)
  }

  /** The nearest next step. Finding people comes before taking anyone anywhere. */
  private def goalPlace: Pixel = {
    val missing = open.flatMap(
      _.filter(goal => goal.kind == "bring" && !escorting.exists(e => e._1 == goal && e._2.size >= goal.n))
        .flatMap(goalPixel)
    )
    val choices = if (missing.nonEmpty) missing else open.flatMap(_.flatMap(goalPixel))
    // Stay with the last choice while it is still to be done, or an army half way between two would go back and forth
    heading = heading
      .flatMap(last => choices.find(_.pixelDistance(last) < 32 * 8))
      .orElse(Maff.minBy(choices)(armyCenter.groundPixels))
    heading.getOrElse(nextTarget())
  }

  /** Beside the town hall nearest to this unit, on the mineral side: as far from trouble as we have. */
  private def shelter(unit: FriendlyUnitInfo): Pixel = Maff
    .minBy(With.geography.ourBases.filter(_.townHall.isDefined))(base =>
      unit.pixelDistanceCenter(base.heart.center)
    )
    .map(base =>
      if (base.minerals.isEmpty) base.heart.center
      else base.townHallArea.center.project(Maff.centroid(base.minerals.map(_.pixel)), 90)
    )
    // Not home through the middle of the enemy
    .map(home => if (barred(unit.pixel, home)) unit.pixel else home)
    .getOrElse(armyCenter)

  private val enemyBuildings: Vector[Tile] = brief
    .at("enemyBuildings")
    .asJsonList
    .asScala
    .map(building => Tile(building.at("tile").at(0).asInteger, building.at("tile").at(1).asInteger))
    .toVector

  /** Enemy buildings, as the mission places them, stand along the straight way between these. */
  private def barred(from: Pixel, to: Pixel): Boolean = {
    val steps      = Math.max(1, (from.pixelDistance(to) / 96).toInt)
    lazy val there = enemyBuildings
      .filter(tile =>
        !tile.visible || With.units.enemy.exists(u =>
          IsBuilding(u) && u.likelyStillThere && u.pixelDistanceCenter(tile.center) < 96
        )
      )
      .map(_.center)
    steps > 8 && (0 to steps).exists(i => {
      val point = from.project(to, from.pixelDistance(to) * i / steps)
      there.exists(_.pixelDistance(point) < 32 * 8)
    })
  }

  /** Everybody the goal wants is ours, and the script that wakes the enemy is kept waiting. The enemy has no money until
    * then, so there is time to build.
    */
  private var slipping = false

  /** Once let go, for good: the script pauses the game while it plays, and would wait for ever if we took the screen
    * back.
    */
  private var letGo   = false
  private var letGoAt = 0

  /** At the end of their route people wait just outside the goal. The victory script also pauses the game and moves the
    * screen, and if it starts while the first script still waits for the screen, neither ever finishes.
    */
  private def gathered: Boolean = escorting.forall(e =>
    e._2.forall(u =>
      if (escortRoute.nonEmpty) u.pixelDistanceCenter(escortRoute.last.center) < 32 * 4
      else inside(u, e._1.box.get)
    )
  )

  /** The first script pauses the game while it runs, so a few seconds of game time later it is over. */
  private def staging: Boolean =
    holdScreen && escortRoute.nonEmpty && (!letGo || With.framesSince(letGoAt) < 72)
  override def holdScreenOn: Option[Pixel] = {
    if (slipping && !letGo && gathered) {
      letGo = true
      letGoAt = With.frame
      With.logger.debug("CAMPAIGN lets go of the screen: everybody has arrived")
    }
    if (slipping && !letGo) Some(farCorner) else None
  }

  /** The script shows our people, our base or its enemy; we show it the corner farthest from home. */
  private lazy val farCorner: Pixel =
    Maff.maxBy(for (x <- Seq(1, With.mapTileWidth - 2); y <- Seq(1, With.mapTileHeight - 2))
      yield Tile(x, y).center)(_.pixelDistance(With.geography.home.center)).get

  /** Goals where the army stands. */
  private val held = new mutable.HashSet[Goal]

  /** Choose who goes, keeping the same ones while they live, and send them once the army has gone ahead. */
  private def escort(marching: Boolean): Unit = {
    val goals = open.headOption.getOrElse(Vector.empty).filter(_.kind == "bring")
    escorting = goals.map(goal => {
      val kept  = escorting.filter(_._1 == goal).flatMap(_._2).filter(_.alive).take(goal.n)
      val fresh = With.units.ours
        .filter(u =>
          u.complete && goal.matches(u) && !u.unitClass.isBuilding && !escorted(u) && !Raid.takes(u)
        )
        .toVector
        .sortBy(_.id)
        .take(goal.n - kept.size)
      (goal, kept ++ fresh)
    })
    crossOff()
    val ready = escorting.forall(e => e._2.size >= e._1.n)
    if (!slipping && holdScreen && ready && escorting.nonEmpty)
      With.logger.debug("CAMPAIGN holds the screen so that the script waits")
    slipping = holdScreen && ready && escorting.nonEmpty
    val sent = escorting.map { case (goal, units) =>
      // Reinforcements are always on their way, so a dozen there will do, and once held it takes a real loss to doubt
      // it
      val there = army.count(_.pixelDistanceCenter(goal.center) < 32 * 14)
      if (there * 2 >= army.size || there >= 12) held += goal else if (there < 4) held -= goal
      val arrived = held.contains(goal)
      // A place where something must also be destroyed: the escort goes in to strike
      val strike = plans.head
        .filter(other => other.kind == "destroy" && other.box == goal.box)
        .flatMap(other =>
          With.units.enemy.filter(u => other.matches(u) && u.pixelDistanceCenter(goal.center) < 32 * 6)
        )
        .headOption
      val go = ready && (letGo || escortAtOnce || marching && (arrived || army.isEmpty)) ||
        overseas.isDefined && units.nonEmpty && units.forall(u => connected(u.pixel, goal.center))
      Escort(
        units,
        if (go) goal.center else if (haveBase) With.geography.home.center else armyCenter,
        strike.filter(_ => go),
        going = go,
        route = if (escortRoute.isEmpty || staging) escortRoute else Vector(goal.center.tile)
      )
    }
    val heading = sent.filter(_.going)
    With.blackboard.escorts.set(heading ++
      sent.filterNot(e => e.going || heading.exists(_.units.exists(e.units.contains))) ++
      With.units.ours
        .filter(u => precious(u) && keepOut(u) && !escorted(u) && !ordered(u) && !Raid.takes(u))
        .toVector
        .map(u => Escort(Seq(u), if (haveBase) shelter(u) else armyCenter)))
  }

  /** Log once whether each place can be reached on foot, and the map itself. */
  private var described             = false
  private def describePaths(): Unit = if (!described && With.frame > 24) {
    described = true
    def path(name: String, to: Pixel): Unit = {
      val length =
        if (reachable(to)) f"${armyCenter.walkableTile.groundPixels(to.walkableTile) / 32}%.0f tiles"
        else "NO GROUND PATH"
      With.logger.debug(f"CAMPAIGN path to $name ${to.tile}: $length")
    }
    plans.foreach(_.foreach(goal =>
      (goal.tiles.map(_.center) ++ goal.box.map(_ => goal.center)).foreach(path(goal.kind, _))
    ))
    // The walkable cells, for tools that check routes away from the game
    With.logger.debug("WALKMAP " + (0 until 4 * With.mapTileHeight)
      .map(y =>
        (0 until 4 * With.mapTileWidth)
          .grouped(4)
          .map(_.foldLeft(0)((bits, x) => 2 * bits + (if (With.game.isWalkable(x, y)) 1 else 0)).toHexString)
          .mkString
      )
      .mkString(" "))
    stops.foreach(stop => path("stop", stop.center))
    rescueUnits.foreach(friend => path("friend " + friend._1, friend._2.center))
    rescueBases.foreach(base => path("friendly base", base.center))
  }

  private var marching = false
  // Two ways to say how many set out. "army" goes with "retreat" and stays as it is; "marchAt" grows after each defeat,
  // and "neverBelow" keeps a stalled army at home. A plan should use one or the other; "army" wins if both are there.
  private def wanted = muster.orElse(marchAt).getOrElse(if (holdScreen) 24 else 50)
  private var needed = wanted

  /** The plan was changed in the middle of the game (Branch.scala). What is read with "def" above has changed already. */
  override def planChanged(): Unit = {
    needed = wanted
    if (army.size < needed) marching = false
  }

  /** After each army that came home beaten, the next is so many times larger. */
  private def learn: Double =
    plan.flatMap(p => Option(p.at("learn"))).map(_.asDouble.doubleValue).getOrElse(1.0)

  /** Once we have a base, fill in what an "auto" plan leaves open. */
  private def planForBase(): Unit =
    if (planning && haveBase && With.frame > 48 && (!overseas.isDefined || With.frame > 480)) {
      planning = false
      val filled = plan.getOrElse(Json.`object`())
      AutoPlan.fill(brief, filled, chosen.headOption.toVector.flatten.flatMap(_.places), precious)
      plan = Some(filled)
      orders = StandingOrder.read(plan)
      production = Production.read(plan)
      conquer = Goal.tiles(filled.at("conquer")).filterNot(conquered.contains)
      Campaign.clearWays(filled)
      planChanged()
    }

  /** The largest the army has been since it last came home, and when it became so. */
  private var biggest = 0
  private var grownAt = 0

  /** When the army was last out, and how many set out with it. */
  private var marchedAt = -10000
  private var setOut    = 0

  /** While somebody is left to run it, the route comes before everything else. */
  private var ranAt                = 0
  private def running: Option[Run] = run.filter(route =>
    !foundBase && With.units.ours.exists(u => route.takes(u) && !u.bwapiUnit.isHallucination)
  )

  /** A run that was to fetch us a base is over when we have one. */
  private def foundBase: Boolean = haveBase && rescueBases.nonEmpty

  /** Before the workers and Pylons, which would book the starting money for minutes ahead. */
  override def executeBuild(): Unit = {
    if (production.isEmpty && haveBase && units(Protoss.Pylon) > 0 && units(IsWorker) > 1)
      getWorking(1, Protoss.Gateway)
    // The usual way asks for a Pylon only when the money for everything before it allows, which is often too late
    val due = Math.max(
      Economy.pylonsDue,
      if (
        Economy.roomShort && Economy.powerSpot.isDefined
        && !With.units.ours.exists(u => Protoss.Pylon(u) && !u.complete)
      ) 1
      else 0
    )
    if (due > 0) get(With.units.ours.count(Protoss.Pylon) + due, Protoss.Pylon)
  }

  /** The town halls we had last time; since when the money for another has been there; until when not to ask again. */
  private var halls, affordable, waitUntil = 0

  /** Asked for before the army, which would take all the money. Once the workers have nearly filled the bases we have,
    * the next one is what makes more of everything; some army must be there to hold it.
    */
  private def expand(): Unit = {
    val guards = army.count(_.unitClass.isProtoss)
    // A base with little left to mine counts as gone already: the next takes minutes to pay
    val dry     = With.geography.ourMiningBases.count(_.mineralsLeft < 4000)
    val crowded = units(IsWorker) >= 15 * miningBases && guards >= 6 &&
      (units(Protoss.Gateway) >= 2 || minerals >= 700) &&
      (have(Protoss.CyberneticsCore) || !Campaign.canMake(Protoss.Dragoon)) // The Core first
    // The builder for a third, out in the open, tends to die on the way, and 400 minerals wait for it: only with a big
    // army
    val gasless = miningBases >= 2 && Campaign.canMake(Protoss.Dragoon) && gas < 400 &&
      !With.geography.ourBases.exists(_.gas.nonEmpty)
    // One at a time, unless rich: each keeps 400 minerals from the army
    val founding = With.units.ours.exists(u => u.unitClass.isTownHall && !u.complete) && minerals < 600
    val bases    =
      if (founding) 1
      else Maff.vmax(
        if (army.size > 35) 3 else if (marching || guards > 12) 2 else 1,
        if (gasless) 3 else if (crowded) 2 else 1,
        if (dry > 0 && guards >= 6) miningBases + 1 else 1
      )
    // A builder that cannot get there would keep 400 minerals waiting for ever: after a minute, spend them on something
    // else for two. Without a site the minute does not run, or a base just cleared would wait out the two for nothing
    if (bases <= 1 || units(Protoss.Nexus) != halls || With.geography.sitesOurs.isEmpty) affordable = 0
    halls = units(Protoss.Nexus)
    if (affordable == 0 && minerals >= 400 && With.geography.sitesOurs.nonEmpty) affordable = With.frame
    if (affordable > 0 && With.framesSince(affordable) > 24 * 60) {
      affordable = 0
      waitUntil = With.frame + 24 * 120
      logNoNewBase()
    }
    if (bases > miningBases && With.geography.sitesOurs.isEmpty) Economy.explainSites()
    if (bases > 1 && With.frame >= waitUntil) requireMiningBases(bases)
  }

  /** Say where we could build, and what the builders are doing. */
  private def logNoNewBase(): Unit = {
    val sites = With.geography.sitesOurs.map(_.townHallTile).mkString(" ")
    val asked = With.tactics.produce.queue
      .collect {
        case job: ProduceBuilding if job.buildingClass.isTownHall =>
          val builder   = job.builder.map(b => f"${b.tile} ${b.order}")
          val needsHand = job.trainee.isEmpty && job.needBuilder
          f"at ${job.desiredTile} by $builder, spent ${job.hasSpent}, needed $needsHand, due in ${job.expectedFrames}"
      }
      .mkString("; ")
    With.logger.debug(f"CAMPAIGN no new base after a minute with the money: sites $sites; $asked")
  }

  override def doWorkers(): Unit =
    if (production.exists(_.probes.isDefined)) pumpWorkers(maximumTotal = production.get.probes.get)
    else super.doWorkers()

  /** With a goal left, never stand still: when nothing has got better for "patience" seconds, try the next idea, and say
    * which. Better means: an enemy building fell, a place was taken, the army or the workers grew, or the army got
    * nearer to where it is going.
    */
  private def patience: Int = number("patience").getOrElse(if (auto) 180 else 0)
  private var betterAt, ideas, razed, taken, mostArmy, mostWorkers = 0
  private var closest                                              = Double.MaxValue
  private var bold                                                 = 1.0
  private var aim                                                  = Pixel(0, 0)
  private var wasMarching                                          = false
  private def newIdea(goal: => Pixel): Unit = if (patience > 0 && With.frame % 24 < 6) {
    val fell = With.units.dead.count(u => u.isEnemy && IsBuilding(u))
    val took = conquered.size + finished.size + stops.size
    // An army that has just set out is judged from where it starts, not by how near an earlier one came
    if (marching != wasMarching) {
      wasMarching = marching
      if (marching) closest = Double.MaxValue
    }
    val to = if (marching || !haveBase) Some(goal) else None
    // A new place to go: how near we came to the last one says nothing about this one
    to.filter(_.pixelDistance(aim) > 32 * 8)
      .foreach(place => {
        aim = place
        closest = Double.MaxValue
      })
    val near   = to.map(armyCenter.groundPixels).getOrElse(closest)
    val won    = fell > razed || took != taken
    val better = won || army.size > mostArmy + 1 || units(IsWorker) > mostWorkers || near < closest - 32 * 6
    if (better || betterAt == 0) {
      betterAt = With.frame
      razed = fell
      taken = took
      mostArmy = army.size
      mostWorkers = units(IsWorker)
      closest = near
      if (won) bold = 1.0 // An idea that works is kept until something falls
    } else if (With.framesSince(betterAt) > 24 * patience) {
      val idea = nextIdea()
      // A base we left counts as taken, but leaving it is no gain
      ideas += 1
      betterAt = With.frame
      closest = near
      mostArmy = army.size
      mostWorkers = units(IsWorker)
      taken = conquered.size + finished.size + stops.size
      With.logger.debug(
        f"CAMPAIGN idea $ideas after $patience s without gain: $idea (army ${army.size}, goal ${goal.tile})"
      )
    }
  }

  /** Try something else, and say what. */
  private def nextIdea(): String =
    if (!haveBase) {
      bold = 3.0
      "attack whatever the odds"
    }
    // Not with fewer than decideToMarch sends straight home again
    else if (
      !marching && army.size >= Math.max(12, if (muster.isDefined) retreat else (needed * 3 + 9) / 10)
    ) {
      marching = true
      bold = 1.5
      "set out as we are"
    } else if (marching && ideas % 2 == 0) {
      bold = 3.0
      "press harder"
    } else if (marching && conquer.count(place => !conquered.contains(place)) > 0) {
      conquered += conquer.find(place => !conquered.contains(place)).get
      bold = 1.5
      "leave this base and go for the next"
    } else if (marching) {
      marching = false
      bold = 1.0
      biggest = army.size
      grownAt = With.frame
      needed = Math.min(80, Math.max(needed, army.size + 10))
      s"go home and grow to $needed"
    } else "nothing but build" // Too few to do anything else

  override def executeMain(): Unit = {
    describePaths()
    Raid.update(raids, army.size)
    With.blackboard.raid.set(raids.lift(Raid.index))
    With.blackboard.orders.set(orders)
    if (running.isDefined) ranAt = With.frame
    if (run.isDefined && ranAt > 0 && !foundBase && With.framesSince(ranAt) > 240) {
      // Trying again is quicker than playing on without them
      With.logger.debug("CAMPAIGN gives up: no runner is left")
      With.game.leaveGame()
    }
    if (running.isDefined) {
      With.blackboard.run.set(running)
      With.blackboard.escorts.set(
        With.units.ours
          .filter(u => precious(u) && With.frame > 24 * 25)
          .toVector
          .map(u => Escort(Seq(u), if (haveBase) shelter(u) else u.pixel))
      )
      status("Running the route")
      return
    }
    overseas = if (haveBase) Some(destination).filterNot(connected(With.geography.home.center, _)) else None
    escort(marching || !haveBase)
    planForBase()
    // A Shuttle the mission gave us will do where the limits forbid making one
    if (
      overseas.isDefined &&
      (Campaign.canMake(Protoss.Shuttle) ||
        Campaign.limits.usable(UnitType.Protoss_Shuttle) && With.units.existsOurs(Protoss.Shuttle))
    ) {
      crossWater()
      return
    }
    overseas = None
    // With workers but no town hall, settle where the mission put us; RequireEssentials places the town hall
    val settling = !haveBase && rescueBases.isEmpty && With.units.ours.exists(_.unitClass.isWorker)
    if (!haveBase && !settling) {
      // There is nothing to go back to, so be bold
      if (!rest()) goTo(
        if (rescueBases.nonEmpty) rescuePoint.get else nextStop.getOrElse(destination),
        boldness = Math.max(2.0, bold)
      )
      if (bold >= 3.0) With.blackboard.pressOn.set(true)
      newIdea(rescuePoint.filter(_ => rescueBases.nonEmpty).orElse(nextStop).getOrElse(destination))
      return
    }
    if (production.forall(_.expand)) expand()
    With.blackboard.guardNear.set(waitAtHome)
    if (cannons > 0 && units(Protoss.Gateway) >= 1 && army.size >= 6) {
      getWorking(1, Protoss.Forge)
      if (have(Protoss.Forge)) buildCannonsAtBases(cannons)
      if (units(Protoss.Gateway) >= 3) upgradeContinuously(Protoss.GroundDamage)
    }
    if (production.isEmpty) gatewayArmy(Math.max(1, With.geography.ourBases.size) * 4)
    production.foreach(_.request(this))
    val size = army.size
    decideToMarch(size)
    status(f"Army$size of $needed")
    newIdea(nextConquest.getOrElse(destination))
    if (marching) {
      goTo(nextConquest.getOrElse(destination), boldness = bold)
      if (bold >= 3.0) With.blackboard.pressOn.set(true)
    }
  }

  /** Whether an army of this size sets out, goes on or comes home. There is no hurry: it grows until it is overwhelming,
    * or until it stops growing. An attack that failed was too small, so the next comes with more.
    */
  private def decideToMarch(size: Int): Unit = {
    if (size > biggest) {
      biggest = size
      grownAt = With.frame
    }
    val stalled = size >= neverBelow && With.framesSince(grownAt) > 24 * 240
    if (marching) {
      if (setOut == 0) setOut = size
      marchedAt = With.frame
    } else setOut = 0
    // Reinforcements that arrive beyond the enemy cannot come home. Attack from both sides at once, rather than lose
    // them alone. Not those who only wait outside with an enemy outpost beside the way home
    lazy val cutOff = army.count(u =>
      With.geography.ourBases.forall(base => u.pixelDistanceCenter(base.heart.center) > 32 * 45) &&
        barred(u.pixel, With.geography.home.center)
    )
    if (
      !marching && size >= 20 && With.framesSince(marchedAt) > 24 * 120 && cutOff >= 8
      && army.count(u => u.pixelDistanceCenter(With.geography.home.center) < 32 * 30) >= 6
    ) {
      marching = true
      With.logger.debug(f"CAMPAIGN army of $size sets out: $cutOff of them are beyond the enemy")
    }
    // With nothing left to mine at home waiting makes us no stronger, and the enemy's bases have minerals
    val spent = With.geography.ourMiningBases.forall(_.mineralsLeft < 4000) && minerals < 600
    if (muster.isDefined) {
      if (marching && size < retreat) {
        marching = false
        bold = 1.0
        biggest = size
        grownAt = With.frame
        // What was too few is the number that set out, not the number wished for
        needed = Math.max(needed, Math.min(80, (setOut * learn).toInt))
        With.logger.debug(f"CAMPAIGN army of $size goes home to grow to $needed")
      }
      // A minute without growth is a supply block or money kept for a town hall, not an army that has stopped growing.
      // Armies of 62 took bases with 56 to 69 left; those of about 40 that left after such a pause came home with half
      else if (
        !marching &&
        (size >= needed || With.self.supplyUsed200 >= 190 ||
          size >= needed * 0.75 && With.framesSince(grownAt) > 24 * 150 ||
          spent && size > retreat * 5 / 4 && With.framesSince(grownAt) > 24 * 30)
      ) {
        marching = true
        With.logger.debug(f"CAMPAIGN army of $size sets out for ${nextConquest.getOrElse(destination).tile}")
      }
    } else if (marching && size < needed * 0.3) {
      marching = false
      needed = Math.min(80, needed * 3 / 2)
      biggest = size
      grownAt = With.frame
    } else if (
      !marching && (size >= needed || stalled || With.self.supplyUsed200 >= 185 && size >= neverBelow)
    )
      marching = true
  }
}
