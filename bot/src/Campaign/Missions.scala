package Campaign

import Information.Geography.Types.Base
import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import ProxyBwapi.Races.{Protoss, Terran, Zerg}
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Production.ProduceBuilding
import Utilities.UnitFilters.{IsBuilding, IsHatchlike, IsWarrior, IsWorker}
import bwapi.UnitType
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** One thing the mission wants, read from its own victory trigger by tools/maps/brief.py. */
case class Goal(json: Json) {

  /** "destroy", "bring", "rescue" or another of Goal.kinds. */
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

  def owned(unit: UnitInfo): Boolean = players.isEmpty || players.contains(Campaign.slot(unit.player.id))

  /** Goals of a later stage wait until all of the earlier ones are done. */
  val stage: Int = Option(json.at("stage")).map(_.asInteger.intValue).getOrElse(0)

  /** The script does this one by itself. */
  val scripted: Boolean = json.has("scripted")

  /** Whether the bot knows what to do for it. The brief says "unknown" where it cannot read a trigger. */
  val known: Boolean = Goal.kinds.contains(kind)

  lazy val center: Pixel = box
    .map(b => Tile((b(0) + b(2)) / 2, (b(1) + b(3)) / 2).center)
    .orElse(tiles.headOption.map(_.center))
    .getOrElse(With.geography.home.center)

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

  val kinds: Set[String] = Set("destroy", "kill", "bring", "rescue", "build", "carry", "wait", "alone")

  /** The ways to win. A plan file's own come first (tools/play.py puts them in "plans"); then "newPlans", which hold
    * every goal and their stages, if we can do all of at least one way; else what "plans" holds.
    */
  def ways(brief: Json, planned: Boolean): Vector[Vector[Goal]] = {
    def read(key: String): Vector[Vector[Goal]] = Option(brief.at(key))
      .filter(_.isArray)
      .map(_.asJsonList.asScala.map(_.asJsonList.asScala.map(Goal(_)).toVector).toVector)
      .getOrElse(Vector.empty)

    val whole = if (planned) Vector.empty else read("newPlans")
    if (whole.exists(way => way.nonEmpty && way.forall(_.known))) whole else read("plans")
  }

  /** Of the goals still to be done, those of the lowest stage. */
  def next(left: Vector[Goal]): Vector[Goal] = left.filter(_.stage == left.map(_.stage).min)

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
class MissionPlanner(brief: Json, given: Option[Json] = None) extends CampaignGameplan with Dropping {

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

  private val raids: Vector[Raid]                 = plan.map(Raid.read).getOrElse(Vector.empty)
  override protected lazy val drops: Vector[Drop] = Drop.read(given)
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
  private val plans: Vector[Vector[Goal]] = Goal.ways(brief, planned = given.exists(_.has("goals")))

  private var escorting: Vector[(Goal, Vector[FriendlyUnitInfo])] = Vector.empty
  private def escorted(unit: FriendlyUnitInfo): Boolean           = escorting.exists(_._2.contains(unit))
  private var orders: Vector[StandingOrder]                       = StandingOrder.read(plan)
  private var production: Option[Production]                      = Production.read(plan)
  private lazy val scripted: Vector[Goal]                         =
    plans.flatten.filter(goal => goal.scripted && goal.kind == "bring")

  /** Someone the script gives us and then looks for in a certain place: there he stays. */
  private def awaited(unit: FriendlyUnitInfo): Boolean = scripted.exists(_.matches(unit))

  private val siege: Option[Siege]    = Siege.read(plan)
  private def siegeNow: Option[Siege] =
    siege.filter(siege => !siege.over && conquer.forall(conquered.contains))

  private def ordered(unit: FriendlyUnitInfo): Boolean =
    orders.exists(_.takes(unit)) || siegeNow.exists(_.takes(unit)) || Bombard.takes(unit) ||
      Creep.takes(unit)

  private def precious(unit: FriendlyUnitInfo): Boolean = protect.contains(unit.unitClass.id)

  /** Heroes who must live stay out of fights, unless they are all we have. Escorted units follow their own orders. */
  override def keepOut(unit: FriendlyUnitInfo): Boolean = {
    def overWater = if (drop.isDefined) airborne(unit)
    else overseas.exists(goal => Protoss.Shuttle(unit) || !connected(unit.pixel, goal))
    def busy =
      masons.contains(unit) || aside.contains(unit) || convoy.contains(unit) ||
        runningNow.exists(_.matrix.isDefined) && (Protoss.DarkArchon(unit) || Terran.ScienceVessel(unit)) ||
        carrying && carryRoute.nonEmpty && Terran.ScienceVessel(unit) ||
        ferry.exists(_.overlord == unit) ||
        wings.exists(wing => wing.overlord == unit || wing.passenger.contains(unit)) ||
        waiting.exists(_._1 == unit)
    // A town hall we may not lose still has work to do
    def kept = precious(unit) && !unit.unitClass.isBuilding && (haveBase || With.units.ours.exists(u =>
      IsWarrior(u) && !precious(u)
    ))

    Flight.keeps(unit) || unit.unitClass.isWorker && Economy.holdWorkers ||
    !unit.unitClass.isWorker && !unit.unitClass.isBuilding && overWater ||
    Raid.takes(unit) || escorted(unit) || awaited(unit) || ordered(unit) || carrier.contains(unit) ||
    posts.exists(_._2.contains(unit)) || runningNow.exists(_.takes(unit)) ||
    band.contains(unit) || busy || kept
  }

  override def treasured(unit: FriendlyUnitInfo): Boolean = precious(unit)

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

  /** Friends who wait for us while we have a base of our own already: theirs comes first, then each building of theirs
    * we have seen, as they are handed over one by one. Not for Protoss, whose plans are made for play without this.
    */
  private def friendly(u: UnitInfo): Boolean = {
    val p = u.player.bwapiPlayer
    !u.isOurs && u.alive && !p.isNeutral && p.getType == bwapi.PlayerType.RescuePassive
  }

  private def fetchAt: Int = plan.flatMap(p => Option(p.at("fetchAt"))).map(_.asInteger.intValue).getOrElse(5)
  private val called       = new scala.collection.mutable.HashSet[Pixel]
  private def friendsToFetch: Option[Pixel] =
    if (With.self.isProtoss || !haveBase || holding || mass < fetchAt) None
    else {
      val bases = rescueBases.map(_.center).filterNot(b =>
        With.units.ours.exists(u => u.unitClass.isTownHall && u.pixelDistanceCenter(b) < 32 * 8)
      )
      val spots =
        (if (bases.nonEmpty) bases
         else With.units.all.filter(u => friendly(u) && u.unitClass.isBuilding).map(_.pixel).toVector).filter(
          p => connected(With.geography.home.center, p)
        )
      called ++= spots.filter(s =>
        army.count(_.pixelDistanceCenter(s) < 32 * 4) >= 2
      ) // Stood there, and it did not come over to us
      Maff.minBy(spots.filterNot(called.contains))(armyCenter.groundPixels)
    }

  /** Places where arriving opens a door elsewhere or brings us units. Visited before the goal, nearest first. */
  private val stops = new mutable.HashSet[TileRectangle] ++
    (brief.at("stops").asJsonList.asScala ++
      plan.filter(_.has("visit")).map(_.at("visit").asJsonList.asScala).getOrElse(Nil))
      .map(_.asJsonList.asScala.map(_.asInteger.intValue).toVector)
      .map(b => TileRectangle(Tile(b(0), b(1)), Tile(b(2) + 1, b(3) + 1)))

  /** A town hall in the place becomes ours when the script gets to it, and it waits for its own speeches. So the band
    * stays until it is ours, 40 seconds at most: in Brood War Zerg mission 1 more friends come only once all seven
    * Hives are ours.
    */
  private def awaitingHall(place: TileRectangle): Boolean =
    With.self.isZerg && !haveBase && With.units.all.exists(hall =>
      hall.unitClass.isTownHall && !hall.isOurs && hall.alive && place.contains(hall.pixel.tile)
    ) && With.framesSince(since.getOrElseUpdate(place, With.frame)) < 24 * 40

  private val since                   = new scala.collection.mutable.HashMap[TileRectangle, Int]
  private def nextStop: Option[Pixel] = {
    stops --= stops.filter(stop =>
      With.units.ours.exists(u =>
        !u.unitClass.isBuilding && u.unitClass.bwapiType != UnitType.Special_Map_Revealer &&
          stop.contains(u.tile)
      ) && !awaitingHall(stop)
    )
    // In the order in which the way passes them, so that a band driven off its way does not leave one out. Not for
    // Protoss, whose plans are made for play without this
    if (With.self.isZerg && far.isEmpty)
      stops.foreach(stop => far(stop) = armyCenter.groundPixels(stop.center))
    if (With.self.isZerg && !haveBase)
      Maff.minBy(stops.filter(stop => reachable(stop.center)))(far.getOrElse(_, 0.0)).map(_.center)
    else Maff.minBy(stops.map(_.center).filter(reachable))(armyCenter.groundPixels)
  }

  private val far = new scala.collection.mutable.HashMap[TileRectangle, Double]

  /** Whether one can walk from here to there. */
  private def connected(from: Pixel, to: Pixel): Boolean =
    from.walkableTile.groundPixels(to.walkableTile) < 32 * 1000 && Campaign.sameGround(
      from.walkableTile,
      to.walkableTile
    )

  /** Asked only one way round, the answer for an island can be a distance. */
  private def apart(a: Pixel, b: Pixel): Boolean = !connected(a, b) || !connected(b, a)
  private def reachable(to: Pixel): Boolean      = connected(armyCenter, to)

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

  /** The target last chosen for each goal. */
  private val aimedAt = new mutable.HashMap[Goal, Pixel]

  /** Buildings to destroy that are no longer there. */
  private val gone = new mutable.HashSet[Tile]

  /** From "conquer" in the plan: places of enemy bases to destroy, one after another, before the goal itself. "army" is
    * the size, in units, at which the army sets out for each; it comes home to grow again below "retreat". "final",
    * if given, is the size for the goal itself, once all of them have fallen.
    */
  private var conquer: Vector[Tile] = Goal.tiles(plan.map(_.at("conquer")).orNull)
  private def muster: Option[Int]   =
    number("final").filter(_ => conquer.nonEmpty && conquer.forall(conquered.contains)).orElse(number("army"))

  /** After a first small army the great one keeps to a third of its own size: the few left of a beaten great army must
    * not go on at a main base.
    */
  private def retreat: Int = {
    val least = number("retreat").getOrElse(20)
    if (
      !With.self.isProtoss && plan.exists(_.has("final")) && conquer.nonEmpty &&
      conquer.forall(conquered.contains)
    ) Math.max(least, muster.getOrElse(0) * 3 / 8)
    else least
  }

  /** From "settle" in the plan: we want a base at each of these places, and any building left there keeps the creep on
    * it.
    */
  private def settle: Boolean = plan.exists(_.has("settle"))

  /** "fortress": {"at": [x, y], "cannons": N, "free": [box]}. Before anybody is taken to a goal, the army stands beside
    * the place, two Probes put N Photon Cannons round it, and we grow to full strength with our weapons improved. They
    * go on building after that.
    */
  private lazy val fortress: Option[Json] = plan.flatMap(p => Option(p.at("fortress")))
  private lazy val fortressAt: Pixel      = {
    val a = fortress.get.at("at")
    Tile(a.at(0).asInteger, a.at(1).asInteger).center
  }

  private def fortressCannons: Int = With.units.ours.count(u =>
    Protoss.PhotonCannon(u) && u.complete && u.pixelDistanceCenter(fortressAt) < 32 * 16
  )

  /** "wait": where the heroes stay once ten Cannons stand. At home they are in danger while the army is away. */
  private def haven: Option[Pixel] =
    if (haveBase && fortress.isDefined && nextConquest.isEmpty && fortressCannons >= 10)
      Goal.tiles(fortress.get.at("wait")).headOption.map(_.center)
    else None

  private var masons: Vector[FriendlyUnitInfo] = Vector.empty
  private var strong                           = false

  /** "now" in the fortress: the heroes go in as soon as the ground is ours and this many Cannons stand, for the enemy
    * grows as well.
    */
  private def early: Option[Int] = fortress.flatMap(f => Option(f.at("now"))).map(_.asInteger.intValue)
  private var walledAt           = 0
  private var foesToldAt         = -1000
  private var manyAt             = 0
  private var richAt             = 0

  /** While a town hall is wanted there, the army leaves the money for it. */
  private def saving: Boolean = haveBase && fortress.isDefined && minedAt == 0 && !(strong && fortress.get.at(
    "now"
  ) == null) && nextConquest.isEmpty && masons.nonEmpty && Goal.tiles(fortress.get.at("town")).exists(t =>
    !With.units.ours.exists(u => u.unitClass.isTownHall && u.tileTopLeft == t)
  )

  private def arming: Boolean = haveBase && fortress.isDefined && !strong

  /** Those who step off a building site: the game takes no order for a building where anybody stands, our own army too.
    */
  private var aside: Set[FriendlyUnitInfo]    = Set.empty
  private val stoodAt                         = new scala.collection.mutable.HashMap[FriendlyUnitInfo, Int]
  private def townSite: Option[TileRectangle] =
    Goal.tiles(fortress.get.at("town")).headOption.map(t => new TileRectangle(t, 4, 3))

  private def town: Option[FriendlyUnitInfo] =
    townSite.flatMap(t => With.units.ours.find(u => u.unitClass.isTownHall && t.contains(u.tile)))

  /** Whether the new town has its workers. The bases at home are nearly empty by then, so without it the minerals run
    * out.
    */
  private def mining: Boolean = townSite.isEmpty || town.exists(h =>
    h.complete && With.units.ours.count(u => u.unitClass.isWorker && u.pixelDistanceCenter(h) < 32 * 12) >= 14
  )

  private var minedAt               = 0
  private def raiseFortress(): Unit = if (haveBase && fortress.isDefined && nextConquest.isEmpty) {
    masons = masons.filter(_.alive)
    With.blackboard.garrison.set(Some(fortressAt))
    recruitMasons()
    With.blackboard.masons.set(masons)
    With.blackboard.fortress.set(Some(Fortress(
      fortressAt,
      Option(fortress.get.at("free")).map(b =>
        TileRectangle(Tile(b.at(0).asInteger, b.at(1).asInteger), Tile(b.at(2).asInteger, b.at(3).asInteger))
      ),
      Goal.tiles(fortress.get.at("town")).toVector
    )))
    clearBuildingSites()
    // The workers at home are killed there or on the road: the new base makes its own
    town.filter(h =>
      h.complete && !h.bwapiUnit.isTraining && minerals >= 50 && With.frame % 48 < 6 && With.units.ours.count(
        u => u.unitClass.isWorker && u.pixelDistanceCenter(h) < 32 * 12
      ) < 18
    )
      .foreach(_.bwapiUnit.train(bwapi.UnitType.Protoss_Probe))
    val wanted  = fortress.get.at("cannons").asInteger.intValue
    val cannons = fortressCannons
    if (minedAt == 0 && townSite.isDefined && mining) {
      minedAt = With.frame
      With.logger.debug("CAMPAIGN fortress base is mining")
    }
    // Enough Cannons for now: the rest is kept, to replace what falls once the clock runs
    With.blackboard.fortressSaves.set(!strong && cannons >= wanted && minerals < 3300)
    // Rich and still not finished: there is no room for more
    if ((cannons >= wanted || cannons * 3 >= wanted * 2 && minerals > 3000) && walledAt == 0) {
      walledAt = With.frame
      With.logger.debug(f"CAMPAIGN fortress has its $cannons Cannons")
    }
    // Nothing more will come out of the ground: what stands has to do
    if (minerals > 150 || With.geography.ourMiningBases.exists(_.mineralsLeft > 1000)) richAt = With.frame
    if (!strong && townSite.isEmpty && With.framesSince(richAt) > 24 * 60) {
      strong = true
      With.logger.debug(f"CAMPAIGN fortress must do with $cannons Cannons: no minerals are left")
    }
    val trained = With.self.getUpgradeLevel(Protoss.GroundDamage) >= 3 &&
      With.self.getUpgradeLevel(Protoss.GroundArmor) >= 2
    // The enemy begins to come in earnest after about 26,000 frames, and each wave costs more than we make. So without
    // a town here the wait ends five minutes after two thirds of the Cannons stand
    if (cannons >= wanted * 2 / 3 && manyAt == 0) manyAt = With.frame
    // With a base there nothing hurries us, and without it losses cannot be replaced. So then there is no time limit,
    // and the log says what is missing
    val pylons = With.units.ours.count(u =>
      Protoss.Pylon(u) && u.complete && u.pixelDistanceCenter(fortressAt) < 32 * 20
    )
    val gates = With.units.ours.count(u =>
      Protoss.Gateway(u) && u.complete && u.pixelDistanceCenter(fortressAt) < 32 * 20
    )
    val missing = if (townSite.isEmpty) Vector.empty
    else Vector(
      (!mining, "the Nexus is not mining"),
      (minerals < 3000, f"only $minerals minerals"),
      (gates < 3, f"$gates Gateways there"),
      (walledAt == 0, f"$cannons Cannons"),
      (With.self.supplyUsed200 < 180, f"supply ${With.self.supplyUsed200}"),
      (raze.nonEmpty, f"to be razed ${raze.mkString(" ")}"),
      (pylons < 16, f"$pylons Pylons there"),
      (2 * army.count(_.pixelDistanceCenter(fortressAt) < 32 * 20) < army.size, "the army is away")
    ).filter(_._1).map(_._2)
    val long = townSite.isEmpty && manyAt > 0 && With.framesSince(manyAt) > 24 * 60 * 5
    if (
      !strong && (long || missing.isEmpty && walledAt > 0 && With.self.supplyUsed200 >= 170 && (trained ||
        With.framesSince(walledAt) > 24 * 60 * 3))
    ) {
      strong = true
      With.logger.debug(
        f"CAMPAIGN fortress ready: $cannons Cannons, supply ${With.self.supplyUsed200}, weapons ${With.self.getUpgradeLevel(Protoss.GroundDamage)}, armour ${With.self.getUpgradeLevel(Protoss.GroundArmor)}"
      )
    }
    if (
      !strong && raze.isEmpty &&
      early.exists(cannons >= _) && army.count(_.pixelDistanceCenter(fortressAt) < 32 * 20) >= retreat
    ) {
      strong = true
      With.logger.debug(
        f"CAMPAIGN fortress: the heroes go in at once, with $cannons Cannons and ${army.size} fighters"
      )
    }
    logFortressFoes()
    if (!strong && missing.nonEmpty && With.frame % 480 == 0)
      With.logger.debug(f"CAMPAIGN fortress waits: ${missing.mkString(", ")}")
    if (With.frame % 480 == 0) With.logger.debug(
      f"CAMPAIGN fortress: $cannons Cannons, base ${if (mining) "mining"
        else if (town.isDefined) "begun"
        else "missing"}, ${aside.size} stand in its way, builders ${masons.map(u => f"${u.tile} ${u.order}").mkString("; ")}, weapons ${With.self.getUpgradeLevel(Protoss.GroundDamage)}, armour ${With.self.getUpgradeLevel(Protoss.GroundArmor)}"
    )
  }

  /** The builders, once enough of the army stands there to cover them. */
  private def recruitMasons(): Unit = {
    def most   = if (minerals > 1200) 8 else 4
    def manned = army.count(_.pixelDistanceCenter(fortressAt) < 32 * 20) >= 20
    if (With.frame % 24 == 0 && masons.size < most && (raiding || manned))
      masons ++= Maff.minBy(With.units.ours.filter(u =>
        Protoss.Probe(u) && u.complete && !masons.contains(u) && u.intent.toBuild.isEmpty &&
          connected(u.pixel, fortressAt)
      ))(_.pixel.groundPixels(fortressAt))
  }

  /** Whoever stands where a builder is to begin steps off for a while. */
  private def clearBuildingSites(): Unit = {
    def inTheWay(site: TileRectangle, builders: Vector[FriendlyUnitInfo]) = With.units.ours.filter(u =>
      !u.unitClass.isBuilding && !u.flying && !builders.contains(u) && !precious(u) && u.canMove &&
        site.contains(u.tile)
    )
    // All builders but the nearest are in the way too
    val builder = townSite.flatMap(t => Maff.minBy(masons)(_.pixelDistanceCenter(t.center)))
    // Who steps off goes back to his place in the line, which is there, unless he is kept off it for a while
    if (saving && minerals >= 300) townSite.map(_.expand(2, 2)).foreach(t =>
      inTheWay(t, builder.toVector).foreach(stoodAt(_) = With.frame + 480)
    )
    // Nor can a Pylon go down in a crowd: the builder would be sent from one place to the next
    MasonLog.sites.foreach(t =>
      inTheWay(t, masons).foreach(u => stoodAt(u) = Math.max(stoodAt.getOrElse(u, 0), With.frame + 72))
    )
    aside = stoodAt.filter(e => e._1.alive && With.frame < e._2).keySet.toSet
    With.blackboard.aside.set(aside.toSeq)
  }

  /** Says who attacks the fortress. */
  private def logFortressFoes(): Unit =
    if (With.framesSince(foesToldAt) >= 240) {
      foesToldAt = With.frame
      With.logger.debug("CAMPAIGN fortress attacked by " + With.units.enemy.filter(e =>
        e.alive && e.visible && !e.unitClass.isBuilding && e.pixelDistanceCenter(fortressAt) < 32 * 24
      ).groupBy(e => f"${e.unitClass} of ${e.player.name}").map(g => f"${g._2.size} ${g._1}").mkString(", "))
    }

  private val conquered = new mutable.HashSet[Tile]

  /** A building that keeps a place the enemy's. Not one that shoots only at the sky: it does a ground army no harm, and
    * it may stand on a ledge the army cannot reach or see, which would then wait for ever.
    */
  private def stands(unit: UnitInfo, place: Tile, tiles: Int): Boolean =
    IsBuilding(unit) && !Economy.beacon(unit) && !unit.flying && unit.likelyStillThere &&
      unit.pixelDistanceCenter(place.center) < 32 * tiles &&
      (unit.unitClass.attacksGround
        || settle && unit.pixelDistanceCenter(place.center) < 32 * 10
        // Anything that stands on the site of our Nexus
        || fortress.isDefined && unit.pixelDistanceCenter(fortressAt) < 32 * 15
        || !unit.unitClass.attacksAir) &&
      // Up on a cliff nearby it belongs to another base
      unit.pixel.walkableTile.groundPixels(place.walkableTile) < 32 * 2 * tiles

  /** "raze" in the fortress: bases that feed the attacks on it. Before the clock starts the whole army, grown to 190
    * supply from the new base, goes out and destroys them, hatcheries first, and comes back. Too few left: back to
    * grow, and out again.
    */
  private def raze: Vector[Tile] = Goal.tiles(fortress.get.at("raze")).toVector.filterNot(conquered.contains)
  private var raiding            = false

  private def raid: Option[Pixel] = if (strong || !mining && !raiding && early.isEmpty) None
  else {
    raze.headOption.foreach(t =>
      if (
        raiding && army.count(_.pixelDistanceCenter(t.center) < 32 * 14) >= 5 &&
        (t.visible || With.framesSince(t.lastSeen) < 240) && !With.units.enemy.exists(stands(_, t, 13))
      ) {
        conquered += t
        With.logger.debug(f"CAMPAIGN razed $t with ${army.size} left")
      }
    )
    val was = raiding
    raiding = raze.nonEmpty && (if (raiding) army.size >= 35
                                else With.self.supplyUsed200 >= (if (early.isDefined) 170 else 190))
    if (raiding != was)
      With.logger.debug(f"CAMPAIGN army of ${army.size} ${if (raiding) "goes out to raze " + raze.head
        else "returns to the fortress"}")
    raze.headOption.filter(_ => raiding).map(t => {
      val all = With.units.enemy.filter(stands(_, t, 13)).toVector
      Maff.minBy(Maff.orElse(all.filter(_.unitClass.isTownHall), all).map(_.pixel))(armyCenter.groundPixels)
        .getOrElse(t.center)
    })
  }

  /** From "ranks" in the plan: when the army has drawn out into a line, those in front hold where they are until most
    * of the others are there too, for 45 seconds at most. A large army on a narrow road is a hundred tiles long, and
    * dies a few at a time.
    */
  private lazy val closed: Boolean    = plan.exists(_.has("ranks"))
  private var holdAt: Option[Pixel]   = None
  private var holdSince, holdNext     = 0
  private def ranks(to: Pixel): Pixel = if (!closed || army.size < 20) to
  else {
    val walkers = army.filterNot(_.flying).map(u => (u.pixel, u.pixel.groundPixels(to))).sortBy(_._2).toVector
    if (walkers.isEmpty) return to
    val front = walkers(walkers.size / 12)
    val near  = walkers.count(_._2 < front._2 + 32 * 18).toDouble / walkers.size
    if (holdAt.isDefined && (near >= .65 || With.framesSince(holdSince) > 24 * 45)) {
      With.logger.debug(
        f"CAMPAIGN ranks closed at ${holdAt.get.tile} after ${With.framesSince(holdSince)} frames, ${(100 * near).toInt}%% there"
      )
      holdAt = None
      holdNext = With.frame + 24 * 15
    } else if (holdAt.isEmpty && With.frame >= holdNext && near < .5 && walkers.last._2 > 32 * 30) {
      holdAt = Some(front._1)
      holdSince = With.frame
      With.logger.debug(f"CAMPAIGN ranks: holding at ${front._1.tile}, ${(100 * near).toInt}%% there")
    }
    holdAt.getOrElse(to)
  }

  /** From "halts" in the plan: places of "conquer" that count only once two thirds of the army stand there, or after a
    * minute and a half. A large army that sets out from home comes to the first Cannons in a line a hundred tiles long.
    */
  private lazy val halts: Set[Tile]      = plan.map(p => Goal.tiles(p.at("halts")).toSet).getOrElse(Set.empty)
  private val haltedAt                   = new scala.collection.mutable.HashMap[Tile, Int]
  private def gathered(t: Tile): Boolean = {
    val there = army.count(_.pixelDistanceCenter(t.center) < 32 * 14)
    there >= 5 && (!halts.contains(t) || there >= army.size * 2 / 3 ||
      With.framesSince(haltedAt.getOrElseUpdate(t, With.frame)) > 24 * 90)
  }

  /** Where to attack for the next base to conquer; one is done when the army stands there and sees no building. */
  private def nextConquest: Option[Pixel] = if (production.exists(_.banking)) None
  else {
    val next = conquer.find(place => !conquered.contains(place))
    next.foreach(place =>
      if (
        gathered(place)
        && (place.visible || With.framesSince(place.lastSeen) < 240)
        && !With.units.enemy.exists(stands(_, place, 13))
      ) {
        conquered += place
        With.logger.debug(f"CAMPAIGN conquered $place with ${army.size} left")
        needed = Math.max(needed, wanted)
        // Home to grow only after real losses: with nearly all left, the walk home and back costs more than the few
        // missing
        if (mass < needed * 2 / 3) {
          marching = false
          biggest = mass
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
    case "destroy" | "kill" =>
      val known = With.units.enemy
        .filter(u => goal.matches(u) && goal.owned(u) && u.likelyStillThere)
        .map(_.pixel)
        .toVector ++ Orphans.of(goal).map(_.pixel)
      // Losing sight of a building is not destroying it. Its place stays a target until we stand there and find
      // nothing.
      goal.tiles
        .filterNot(gone.contains)
        .foreach(tile =>
          if (
            Bombard.fallen.exists(_.tileDistanceFast(tile) < 4) ||
            tile.visible && army.exists(_.pixelDistanceCenter(tile.center) < 32 * 5)
            && !known.exists(_.pixelDistance(tile.center) < 32 * 4)
          ) gone += tile
        )
      val left = known ++ goal.tiles.filterNot(gone.contains).map(_.center)
      // The middle of an army jumps between those who fight and those on the way, and the nearest target with it: stay
      // with the last one
      val kept =
        if (With.self.isProtoss) None
        else aimedAt.get(goal).flatMap(last => left.find(_.pixelDistance(last) < 32 * 2))
      val next = kept.orElse(Maff.minBy(left)(armyCenter.groundPixels))
      next.foreach(aimedAt(goal) = _)
      next.orElse(Some(nextTarget()))
    case "bring" =>
      // Someone we do not have yet must be found first
      if (escorting.exists(e => e._1 == goal && e._2.size >= goal.n)) Some(outside(goal))
      else Maff.minBy(
        rescueUnits
          .filter(friend => goal.unit.isNumber && friend._1 == goal.unit.asInteger.intValue)
          .map(_._2.center)
      )(armyCenter.groundPixels)
    case "rescue" => Maff.minBy(goal.tiles.map(_.center))(armyCenter.groundPixels)
    // Once we hold the place the army stands beyond it, or the carrier cannot get through the crowd
    case "carry" =>
      if (With.self.isProtoss || !haveBase || !held.contains(goal)) Some(goal.center)
      else Some(beyond.getOrElseUpdate(goal, farSideOf(goal)))
    // What was won must be held. But where only a worker had to go nothing was won, and nobody has to stay
    case "wait" =>
      val goals   = chosen.flatten
      val nothing = haveBase && goals.exists(expendable) &&
        !goals.exists(g => finished.contains(g) && !expendable(g))
      Some(if (nothing) With.geography.home.center else waitingPlace)
    case _ => None
  }

  private val beyond   = new mutable.HashMap[Goal, Pixel]
  private val outsides = new mutable.HashMap[Goal, Pixel]

  /** A place past the goal, seen from home, if one can walk on from the goal to there. */
  private def farSideOf(goal: Goal): Pixel = {
    val far    = goal.center.project(With.geography.home.center, -32 * 10)
    val usable = (
      far.tile.valid
        && connected(goal.center, far)
        && far.walkableTile.groundPixels(goal.center.walkableTile) < 32 * 20
    )
    if (usable) far else goal.center
  }

  /** Where the army stands while someone goes to a place: there, or if he has to be alone in it, or the plan says
    * "apart" as the army would stop up a small one, short of it on our side.
    */
  private def outside(goal: Goal): Pixel = {
    def overlaps(b: Vector[Int], c: Vector[Int]): Boolean =
      c(0) < b(2) && b(0) < c(2) && c(1) < b(3) && b(1) < c(3)

    val alone = goal.box.exists(b =>
      chosen.flatten.exists(other => other.kind == "alone" && other.box.exists(overlaps(b, _)))
    )
    if (!alone && !goal.json.has("apart")) goal.center
    else outsides.getOrElseUpdate(
      goal, {
        val b    = goal.box.get
        val away = Math.max(b(2) - b(0), b(3) - b(1)) / 2 + 9
        val from = if (haveBase) With.geography.home.center else armyCenter
        val ring = for (i <- 0 until 32) yield goal.center.add(
          (Math.cos(i * Math.PI / 16) * 32 * away).toInt,
          (Math.sin(i * Math.PI / 16) * 32 * away).toInt
        )
        val near = ring.filter(p =>
          p.tile.valid
            && p.tile.walkable
            && connected(from, p)
            && (apart(from, goal.center) ||
              p.walkableTile.groundPixels(goal.center.walkableTile) < 32 * 3 * away)
        )
        Maff.minBy(near)(from.groundPixels).getOrElse(if (apart(from, goal.center)) from else goal.center)
      }
    )
  }

  /** Where the last thing that was done was done. */
  private def waitingPlace: Pixel = {
    val before =
      chosen.flatten.filter(g => finished.contains(g) && (g.box.isDefined || g.tiles.nonEmpty))
    Maff.maxBy(before)(_.stage)
      .map(g => if (g.json.has("apart")) outside(g) else g.center)
      .getOrElse(if (haveBase) With.geography.home.center else armyCenter)
  }

  /** Of the ways to win, the shortest in all of those we can read, chosen once: an army that changes its mind wins
    * none of them.
    */
  private lazy val chosen: Vector[Vector[Goal]] = {
    val from                                = if (haveBase) With.geography.home.center else armyCenter
    def length(goals: Vector[Goal]): Double = goals.flatMap(_.places).map(from.groundPixels).sum
    Maff.minBy(plans)(way => (way.count(!_.known), length(way))).toVector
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

  private def built(goal: Goal): Boolean =
    goal.kind == "build" && With.units.ours.count(u => u.complete && goal.matches(u)) >= goal.n

  /** For each way to win, the goals to see to now. */
  private def open: Vector[Vector[Goal]] =
    chosen.map(way => Goal.next(way.filterNot(g => finished.contains(g) || g.scripted || built(g))))

  ////////////
  // Stages //
  ////////////

  /** With stages, each goal has to be seen done, so that the next stage can begin. */
  private lazy val staged: Boolean = chosen.exists(_.map(_.stage).distinct.size > 1)

  /** Too few people to stand in every place at once: they visit one after another, and once there is enough. */
  private def contested(goal: Goal, among: Vector[Goal]): Boolean = staged && {
    val same   = among.filter(_.unit == goal.unit)
    def enough = With.units.ours.count(u => u.complete && !u.unitClass.isBuilding && goal.matches(u))
    same.size > 1 && enough < same.map(_.n).sum
  }

  private var visiting: Option[Goal] = None

  /** The brings to see to now. While the open stage only waits, whoever was brought before stays there. */
  private def brings: Vector[Goal] = {
    val now     = open.flatten
    val brought = chosen.flatten.filter(g => finished.contains(g) && g.kind == "bring" && !g.scripted)
    val all     =
      if (staged && now.nonEmpty && now.forall(_.kind == "wait"))
        brought.filter(_.stage == brought.map(_.stage).max)
      else now.filter(_.kind == "bring")
    val (few, enough) = all.partition(contested(_, all))
    if (few.nonEmpty && !visiting.exists(few.contains)) {
      val from = With.units.ours
        .find(u => u.complete && few.head.matches(u))
        .map(_.pixel)
        .getOrElse(armyCenter)
      visiting = Maff.minBy(few)(g => from.groundPixels(g.center))
    }
    enough ++ visiting.filter(few.contains)
  }

  /** One of our workers will do for this, and we can make another. */
  private def expendable(g: Goal): Boolean = !With.self.isProtoss && g.kind == "bring" && g.unit.isNumber &&
    With.proxy.unitClassesById(g.unit.asInteger).bwapiType == With.self.workerClass.bwapiType && staged

  private def deferred(goal: Goal): Boolean =
    staged && goal.kind == "bring" && !escorting.exists(_._1 == goal)

  private var stage      = -1
  private var stageSince = 0
  private val inSince    = new mutable.HashMap[Goal, Int]
  private val lastAt     = new mutable.HashMap[Goal, (FriendlyUnitInfo, Pixel)]

  private def logStage(now: Vector[Goal]): Unit = {
    val goals = now.map(g => {
      val what  = if (g.kind == "wait") f"${g.json.at("seconds")} s" else s"${g.unit}"
      val where = g.box.map(_.mkString(" [", ",", "]")).getOrElse("")
      g.kind + " " + what + where
    })
    With.logger.debug(f"CAMPAIGN stage $stage: ${goals.mkString("; ")}")
  }

  private def crossOffStages(): Unit = if (staged) {
    val now  = open.flatten
    val last = !chosen.flatten.exists(g => now.headOption.exists(_.stage < g.stage))
    now.headOption.filter(_.stage != stage).foreach(first => {
      stage = first.stage
      stageSince = With.frame
      logStage(now)
    })

    def who(goal: Goal): Vector[FriendlyUnitInfo] = escorting.filter(_._1 == goal).flatMap(_._2)

    now.foreach(goal => who(goal).headOption.foreach(u => lastAt(goal) = (u, u.pixel)))

    // The script can take somebody away on the first step he makes into the place, before we have seen him inside.
    // Had he been killed, the mission would be lost and over. He may fly five tiles between two looks
    def taken(goal: Goal): Boolean = who(goal).isEmpty && lastAt.get(goal).exists { case (u, at) =>
      !u.alive && precious(u) && goal.box.exists(b =>
        TileRectangle(Tile(b(0), b(1)), Tile(b(2), b(3))).expand(8, 8).contains(at.tile)
      )
    }

    def there(goal: Goal): Boolean = goal.kind match {
      case "alone" => With.units.ours.count(u => goal.matches(u) && inside(u, goal.box.get)) == goal.n
      // Stood there, or was then taken away by the script
      case _ =>
        who(goal).size >= goal.n && who(goal).forall(inside(_, goal.box.get)) ||
        inSince.contains(goal) && who(goal).isEmpty || goal.n == 1 && taken(goal)
    }

    def lasting(goal: Goal): Boolean =
      if (there(goal)) With.framesSince(inSince.getOrElseUpdate(goal, With.frame)) >= 24
      else {
        inSince -= goal
        false
      }

    val all = now.filter(_.kind == "bring")
    // What must be so at the same time is done at the same time
    val together  = now.filter(g => g.kind == "alone" || g.kind == "bring" && !contested(g, all))
    val allAtOnce = together.map(lasting).forall(identity)

    def done(goal: Goal): Boolean = goal.kind match {
      case "kill"    => With.units.dead.count(u => goal.matches(u) && goal.owned(u)) >= goal.n
      case "destroy" =>
        !last && goal.tiles.forall(gone.contains) &&
        !With.units.enemy.exists(u => goal.matches(u) && goal.owned(u) && u.likelyStillThere)
      case "bring" | "alone" =>
        if (together.contains(goal)) allAtOnce && !last else visiting.contains(goal) && lasting(goal)
      case "carry" => !last && carrier.exists(u => Carry.holds(u) && inside(u, goal.box.get))
      case "wait"  =>
        // The game's seconds
        val seconds = Option(goal.json.at("seconds")).map(_.asInteger.intValue).getOrElse(0)
        !last && With.framesSince(stageSince) >= 16 * seconds
      case _ => false
    }

    now.filter(done).foreach(goal => {
      finished += goal
      With.logger.debug(
        f"CAMPAIGN stage ${goal.stage}: done with ${goal.kind} ${goal.unit} at ${goal.center.tile}"
      )
    })
  }

  //////////////
  // Carrying //
  //////////////

  /** The worker who carries a thing for us, from the moment it sets out to fetch it. */
  private var carrier: Option[FriendlyUnitInfo] = None
  private var lay: Option[Pixel]                = None
  private var carrying                          = false

  /** From "carryRoute": [[x,y],...], the way the thing is taken by, at once if there is also "escortAtOnce". */
  private lazy val carryRoute: Vector[Pixel] =
    plan.map(p => Goal.tiles(p.at("carryRoute"))).getOrElse(Vector.empty).map(_.center)

  /** The thing is fetched at once, kept beside our town hall, and taken to its place when the army holds that. */
  private def carryThings(): Unit = {
    val wanted = open.flatten.find(_.kind == "carry")
    if (wanted.isEmpty) carrier = None
    wanted.filter(_ => With.frame > 24).foreach(carry)
  }

  private def carry(goal: Goal): Unit = {
    val workers = With.units.ours.filter(u => u.unitClass.isWorker && u.complete).toVector
    carrier = workers.find(Carry.holds).orElse(carrier.filter(u => u.alive && u.unitClass.isWorker))
    if (!carrier.exists(Carry.holds)) {
      if (With.frame % 12 == 0 || lay.isEmpty) lay = Carry
        .lying(goal.unit.asInteger)
        .orElse(lay)
        .orElse(Goal.tiles(Json.array(goal.json.at("from"))).headOption.map(_.center))
      lay.foreach(at =>
        if (carrier.isEmpty) carrier = Maff.minBy(
          workers.filter(u => !u.loaded && u.intent.toBuild.isEmpty && connected(u.pixel, at))
        )(_.pixel.groundPixels(at))
      )
    }
    val there = army.count(_.pixelDistanceCenter(goal.center) < 32 * 14)
    if (there * 2 >= army.size && there > 0 || there >= 12) held += goal else if (there < 4) held -= goal

    // Once on the way it does not turn back each time the army moves on, only from an enemy ahead
    def quiet(worker: FriendlyUnitInfo): Boolean = {
      def ahead = Seq(worker.pixel, worker.pixel.project(goal.center, 32 * 12))
      !With.self.isProtoss && carrying && !With.units.enemy.exists(e =>
        e.canAttackGround && !e.unitClass.isWorker && e.likelyStillThere &&
          ahead.exists(e.pixelDistanceCenter(_) < 32 * 12)
      )
    }

    val go = escortAtOnce ||
      marching && held.contains(goal) ||
      !haveBase && (army.isEmpty || held.contains(goal)) ||
      carrier.exists(quiet) ||
      // To our own base it goes without an army
      !With.self.isProtoss &&
      With.geography.ourBases.exists(_.townHall.exists(_.pixelDistanceCenter(goal.center) < 32 * 15))
    carrying = go && carrier.exists(Carry.holds)
    With.blackboard.carry.set(carrier.flatMap(worker =>
      if (!Carry.holds(worker)) lay.map(Carry(worker, _, "goes to fetch it from"))
      else if (go) Some(Carry(worker, goal.center, "takes it to", carryRoute))
      else Some(Carry(worker, shelter(worker), "keeps it at"))
    ))
  }

  ///////////
  // Posts //
  ///////////

  /** Places that some enemy must never reach, from "guard" in the brief: five fighters at each, and an Overlord to see
    * the hidden ones. The places are filled by turns, and before the army is.
    */
  private var posts: Vector[(Pixel, Vector[FriendlyUnitInfo])] =
    if (sizes.nonEmpty) sizes.map(s => (s._1, Vector.empty[FriendlyUnitInfo])).distinct
    else Option(
      brief.at("guard")
    ).filter(_.isArray).map(_.asJsonList.asScala.map(_.asJsonList.asScala.map(_.asInteger.intValue)).map(b =>
      (Tile((b(0) + b(2)) / 2, (b(1) + b(3)) / 2).center, Vector.empty[FriendlyUnitInfo])
    ).toVector).getOrElse(Vector.empty)

  /** From "posts" in the plan: [[x, y, second, fighters], ...], in place of those of "guard": when each is first
    * needed, and by how many. The earliest is filled first. A place named again wants more from then on; what is needed
    * later than five minutes from now can wait, but who already stands near it takes it at once. Choose places before
    * the box that loses the mission: inside it the enemy has won already.
    */
  private lazy val sizes: Vector[(Pixel, Int, Int)] =
    given.filter(_.has("posts")).map(_.at("posts").asJsonList.asScala.map(p =>
      (
        Tile(p.at(0).asInteger, p.at(1).asInteger).center,
        p.at(2).asInteger.intValue,
        p.at(3).asInteger.intValue
      )
    ).toVector).getOrElse(Vector.empty)

  /** So is a building of ours that must stand, if our base does not surround it. */
  private var wardsKnown = Vector.empty[Pixel]

  private def wards: Vector[Pixel] = {
    if (wardsKnown.isEmpty) wardsKnown = findWards // It may become ours only once we have come
    wardsKnown
  }

  private def findWards: Vector[Pixel] = if (With.self.isProtoss) Vector.empty
  else With.units.ours
    .filter(u =>
      precious(u) && u.unitClass.isBuilding &&
        !With.geography.ourBases.exists(_.townHallArea.center.pixelDistance(u.pixel) < 32 * 9)
    )
    .map(_.pixel)
    .toVector

  /** Fighters hatched at an outpost wait at the post near them until the army marches: one by one they would die on the
    * way home, past the enemy. They count as army all the same.
    */
  private var waiting: Vector[(FriendlyUnitInfo, Pixel)] = Vector.empty
  override protected def army: Vector[FriendlyUnitInfo]  =
    if (waiting.isEmpty) super.army else super.army ++ waiting.map(_._1).filter(_.alive)

  private def waitAtPosts(taken: FriendlyUnitInfo => Boolean): Unit = {
    val home = With.geography.ourMiningBases.map(Economy.foot(_).center)
    waiting = if (sizes.isEmpty || marching || home.isEmpty) Vector.empty
    else With.units.ours.filter(u =>
      IsWarrior(u) && u.canAttackGround && !u.flying && !taken(u)
    ).toVector.flatMap(u => {
      val far = home.map(u.pixel.groundPixels(_)).min
      Maff.minBy(posts.map(_._1))(u.pixel.groundPixels(_)).filter(p =>
        far > 32 * 40 && u.pixel.groundPixels(p) < 0.6 * far
      ).map(p => (u, p))
    })
  }

  private def keepPosts(): Unit =
    if ((With.frame > 24 || With.self.isZerg) && (posts.nonEmpty || wards.nonEmpty)) {
      posts ++= wards
        .filterNot(ward => posts.exists(_._1 == ward))
        .map(ward => (ward, Vector.empty[FriendlyUnitInfo]))
      posts = posts.map { case (at, there) => (at, there.filter(_.alive)) }
      // Friends who were guarding it when they became ours go on doing so. The Marines see to the Bunkers there
      // (TacticTerran)
      if (With.self.isTerran && wardsKnown.nonEmpty) {
        val near = With.units.ours.filter(u =>
          IsWarrior(u) && !Terran.Marine(u) && !u.flying && !precious(u) && !posts.exists(_._2.contains(u))
        ).toVector
        posts = posts.map { case (at, there) =>
          if (wardsKnown.contains(at)) (at, there ++ near.filter(_.pixelDistanceCenter(at) < 32 * 14))
          else (at, there)
        }
      }
      // From the first moment: those who stand two steps from a post must not set off for home, past the enemy
      if (With.frame % 24 == 0 || With.frame < 24 && With.self.isZerg) fillPosts()
      With.blackboard.posts.set(posts.map { case (at, there) =>
        def extra =
          waiting.collect { case (u, post) if post == at && u.alive && !there.contains(u) => u }
        Post(at, there ++ extra)
      })
    }

  private def fillPosts(): Unit = {
    def taken(u: FriendlyUnitInfo): Boolean =
      posts.exists(_._2.contains(u)) || escorted(u) || precious(u) || ordered(u) || carrier.contains(u) ||
        !u.complete || u.loaded

    // Posts needed within five minutes, and those needed later
    val soon = sizes.sortBy(_._2).groupBy(_._2 * 16 < With.frame + 16 * 300)

    def bySize(due: Boolean, near: Boolean) = soon.getOrElse(due, Vector.empty).flatMap(size => {
      val i = posts.indexWhere(_._1 == size._1)
      (1 to size._3).map(round => (round, i, near))
    })

    // (round, post, only from nearby): the post gets one more fighter in that round
    val rounds =
      if (sizes.isEmpty) (for (round <- 1 to 5; i <- posts.indices) yield (round, i, false)).toVector
      else bySize(due = true, near = true) ++ bySize(due = false, near = true) ++
        bySize(due = true, near = false)

    rounds.foreach { case (round, i, near) =>
      val (at, there) = posts(i)

      // Not past the enemy, a few at a time
      def fighter = Maff.minBy(With.units.ours.filter(u =>
        IsWarrior(u) && u.canAttackGround && !u.flying && !taken(u) && connected(u.pixel, at) &&
          (!near || u.pixel.groundPixels(at) < 32 * 20) &&
          (Canals.way(u.pixel, at) < 32 * 64 || !barred(u.pixel, at))
      ))(u => Canals.way(u.pixel, at))

      def overlord = Maff.minBy(With.units.ours.filter(u => Zerg.Overlord(u) && !taken(u)))(
        _.pixelDistanceCenter(at)
      )

      val more =
        (if (there.count(_.canAttack) < round) fighter else None) ++
          (if (With.self.isZerg && !near && !there.exists(Zerg.Overlord(_))) overlord else None)
      posts = posts.updated(i, (at, there ++ more))
      if (With.self.isZerg) more.foreach(u =>
        With.logger.debug("CAMPAIGN post " + at.tile + " takes " + u.unitClass + " from " + u.tile)
      )
    }
    waitAtPosts(taken)
  }

  /** Buildings that are part of the victory, whether or not the build list has them. */
  private def askGoalBuildings(): Unit = if (haveBase && units(IsWorker) >= 12)
    open.flatten.filter(g => g.kind == "build" && g.unit.isNumber).foreach(goal => {
      val building = With.proxy.unitClassesById(goal.unit.asInteger)
      val required = building.bwapiType.requiredUnits.keySet.toArray(Array.empty[UnitType])
      if (
        Campaign.canMake(building)
        && required.forall(r => With.units.ours.exists(u => u.complete && u.unitClass.bwapiType == r))
      ) get(goal.n, building)
    })

  /** The mission is lost when this many of the game's seconds have gone by. A clock that comes with a thing to be
    * carried is not one of these: it runs only while nobody is beside the thing.
    */
  private lazy val deadline: Option[Int] = Option(brief.at("deadline"))
    .filter(_.isNumber)
    .map(_.asInteger.intValue)
    .filterNot(_ => chosen.flatten.exists(_.kind == "carry"))

  /** "lateAt" in the plan: after this part of the time the army goes as it is. */
  private def late: Boolean = deadline.exists(seconds =>
    With.frame > 16 * seconds * plan.flatMap(p => Option(p.at("lateAt"))).map(_.asDouble.doubleValue)
      .getOrElse(0.5)
  )

  /** The goal the army is going to now. */
  private var heading: Option[Pixel] = None
  private def destination: Pixel     = placeToClear.getOrElse(goalPlace)

  /** Whoever walks is no use for what is left: the place to go next cannot be reached on foot. */
  def someByAir: Boolean = haveBase && With.frame > 240 && open.flatten
    .filter(g => g.kind == "destroy" && !deferred(g))
    .exists(g => g.tiles.exists(t => !gone.contains(t) && !connected(With.geography.home.center, t.center)))

  def onlyByAir: Boolean = haveBase && With.frame > 240 &&
    !connected(With.geography.home.center, nextConquest.getOrElse(destination))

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
      _.filter(goal =>
        goal.kind == "bring" && !deferred(goal) &&
          !escorting.exists(e => e._1 == goal && e._2.size >= goal.n)
      ).flatMap(goalPixel)
    )
    val every =
      if (missing.nonEmpty) missing else open.flatMap(_.filterNot(deferred).flatMap(goalPixel))
    // What stands where nobody can walk is left for the end
    val choices =
      if (With.self.isTerran && haveBase) Maff.orElse(every.filter(reachable), every).toVector else every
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
    .getOrElse(Campaign.movingTo.getOrElse(armyCenter))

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

  /** Everybody the goal wants is ours, and the script that wakes the enemy is kept waiting. The enemy has no money
    * until then, so there is time to build.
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

  override def scene: Option[Pixel] =
    running.filter(r => r.touch.contains(r.route.last)).map(_.route.last.center)
      .filter(p =>
        With.units.ours.exists(u => running.exists(_.takes(u)) && u.pixelDistanceCenter(p) < 32 * 16)
      ).map(p =>
        chosen.toVector.flatten.filter(
          _.box.isDefined
        ).map(_.center).find(_.pixelDistance(p) < 32 * 4).getOrElse(p)
      )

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

  private val held = new mutable.HashSet[Goal]

  /** Zerg have no Shuttles. For one of ours who has to stand on ground that nobody can walk to: Ventral Sacs, and an
    * Overlord.
    */
  private var ferry: Option[Ferry] = None

  /** "wings": so many more Overlords fly the ferry's way, the first two with a passenger as well, the others to be shot
    * at.
    */
  private var wings: Vector[Ferry]        = Vector.empty
  private var toldWay                     = -10000
  private def overWater(g: Goal): Boolean =
    With.self.isZerg && haveBase && g.box.isDefined && apart(With.geography.home.center, g.center)

  /** "together": [x, y, tiles, n]. Once n of our fighting flyers have been so near that place, the Overlord sets out,
    * though the others still have something to destroy where it goes. "ferryBy" is its way, and "ferryTo" where it sets
    * him down, if not in the middle.
    */
  private var joined         = false
  private def flyersOut: Int = With.units.ours.count(u =>
    u.flying && u.canAttack && u.pixelDistanceCenter(With.geography.home.center) > 32 * 20
  )

  private def together: Boolean = {
    // Those who went are lost: the next Overlord waits for the next lot
    if (joined && !ferry.exists(_.passenger.exists(_.loaded)) && flyersOut < 12) joined = false
    if (!joined) plan.flatMap(p => Option(p.at("together"))).foreach(t => {
      val place = Tile(t.at(0).asInteger, t.at(1).asInteger).center
      joined = With.units.ours.count(u =>
        u.flying && u.canAttack && u.pixelDistanceCenter(place) < 32 * t.at(2).asInteger
      ) >= t.at(3).asInteger
      if (joined)
        With.logger.debug(f"CAMPAIGN the flyers are at ${place.tile}: the Overlord takes him aboard")
    })
    joined
  }

  private def ferryOver(goals: Vector[Goal]): Unit = {
    val sacs = With.self.getUpgradeLevel(Zerg.OverlordDrops) > 0
    if (chosen.flatten.exists(g => g.kind == "bring" && overWater(g)) && !sacs && units(IsWorker) >= 20) {
      get(1, Zerg.Lair)
      get(Zerg.OverlordDrops)
      Campaign.savingGas = With.units.ours.exists(u => Zerg.Lair(u) && u.complete) && !With.units.ours.exists(
        u => u.upgrading && u.upgradingType == Zerg.OverlordDrops
      )
    } else Campaign.savingGas = false
    if (With.self.isZerg && With.framesSince(toldWay) > 2400) {
      toldWay = With.frame
      chosen.flatten.filter(_.kind == "bring").foreach(g => {
        val (a, b)          = (With.geography.home.center.walkableTile, g.center.walkableTile)
        def region(t: Tile) = Option(With.game.getRegionAt(t.center.x, t.center.y)).map(r =>
          f"${r.getID} group ${r.getRegionGroupID} open ${r.isAccessible}"
        ).getOrElse("none")
        With.logger.debug(
          f"CAMPAIGN way to ${g.center.tile}: from $a ${a.groundPixels(b)}%.0f, back ${b.groundPixels(a)}%.0f, regions ${region(a)} and ${region(b)}, over water ${overWater(g)}, sacs $sacs"
        )
      })
    }
    val old  = ferry.filter(_.overlord.alive)
    val bird = old.map(_.overlord).orElse(goals.headOption.flatMap(g =>
      Maff.minBy(With.units.ours.filter(u =>
        Zerg.Overlord(u) && u.complete && !wings.exists(_.overlord == u) && !posts.exists(_._2.contains(u))
      ))(_.pixelDistanceCenter(if (plan.exists(_.has("wings"))) With.geography.home.center else g.center))
    ))
    val next = goals.flatMap(g =>
      escorting.filter(_._1 == g).flatMap(_._2).filter(u => u.loaded || apart(u.pixel, g.center)).map(u =>
        (u, g)
      )
    ).headOption
    // Whoever has to be alone is alone when the Overlord has left as well
    ferry = if (!sacs) None
    else next.flatMap(n =>
      bird.map(Ferry(
        _,
        Some(n._1),
        plan.flatMap(p => Goal.tiles(p.at("ferryTo")).headOption).map(_.center).getOrElse(n._2.center),
        plan.map(p => Goal.tiles(p.at("ferryBy"))).getOrElse(Vector.empty),
        hold = plan.exists(_.has("together")) && flyersOut < 12,
        meet = orders.flatMap(_.meet).headOption
      ))
    ).orElse(old.map(o =>
      if (o.passenger.isEmpty) o else Ferry(o.overlord, None, With.geography.home.center)
    ))
    With.blackboard.ferry.set(ferry)
    val many = plan.flatMap(p => Option(p.at("wings"))).map(_.asInteger.intValue).getOrElse(0)
    if (many > 0) {
      val lead = ferry.filter(_.passenger.isDefined)
      if (lead.isEmpty) wings = Vector.empty
      else if (wings.isEmpty && !lead.get.passenger.get.loaded) {
        val others = With.units.ours.filter(u =>
          u.complete && u.unitClass == lead.get.passenger.get.unitClass &&
            !lead.get.passenger.contains(u) && u.pixelDistanceCenter(With.geography.home.center) < 32 * 45
        ).toVector.take(2)
        wings = With.units.ours.filter(u =>
          Zerg.Overlord(u) && u.complete && u != lead.get.overlord && u.loadedUnits.isEmpty &&
            !posts.exists(_._2.contains(u))
        ).toVector.sortBy(_.pixelDistanceCenter(With.geography.home.center)).take(many)
          .zipWithIndex.map { case (o, i) =>
            lead.get.copy(
              overlord = o,
              passenger = others.lift(i),
              decoy = true,
              after = 24 + 45 * (i + 1) /* one after another, so that not all are shot at once */
            )
          }
        With.logger.debug(f"CAMPAIGN ${wings.size} more Overlords go along, ${others.size} with a passenger")
      }
      wings = wings.filter(w =>
        w.overlord.alive && w.passenger.forall(p => p.alive && (p.loaded || apart(p.pixel, w.to)))
      ).map(_.copy(hold = lead.exists(_.hold)))
      With.blackboard.wings.set(wings)
    }
  }

  /** Choose who goes, keeping the same ones while they live, and send them once the army has gone ahead. */
  private def escort(marching: Boolean): Unit = {
    val goals = brings
    // With stages one unit may have several places to go to, so only those taken for an open goal are busy
    val taken = new mutable.HashSet[FriendlyUnitInfo]
    if (staged) taken ++= escorting.filter(e => goals.contains(e._1)).flatMap(_._2)
    escorting = goals.map(goal => {
      val kept  = escorting.filter(_._1 == goal).flatMap(_._2).filter(_.alive).take(goal.n)
      val fresh = With.units.ours
        .filter(u =>
          u.complete && goal.matches(u) && !u.unitClass.isBuilding &&
            (if (staged) !taken(u) else !escorted(u)) && !Raid.takes(u) && !carrier.contains(u)
        )
        .toVector
        .sortBy(u =>
          if (plan.exists(_.has("together"))) u.pixelDistanceCenter(With.geography.home.center) else u.id
        )
        .take(goal.n - kept.size)
      if (staged) taken ++= fresh
      (goal, kept ++ fresh)
    })
    crossOff()
    crossOffStages()
    val ready = escorting.forall(e => e._2.size >= e._1.n)
    if (!slipping && holdScreen && ready && escorting.nonEmpty)
      With.logger.debug("CAMPAIGN holds the screen so that the script waits")
    slipping = holdScreen && ready && escorting.nonEmpty
    val sent = escorting.map { case (goal, units) =>
      // Reinforcements are always on their way, so a dozen there will do, and once held it takes a real loss to doubt
      // it
      val there = army.count(_.pixelDistanceCenter(outside(goal)) < 32 * 14)
      if (there * 2 >= army.size || there >= 12) held += goal else if (there < 4) held -= goal
      val arrived = held.contains(goal)
      // A place where something must also be destroyed: the escort goes in to strike
      val strike = plans.head
        .filter(other => other.kind == "destroy" && other.box == goal.box)
        .flatMap(other =>
          With.units.enemy.filter(u => other.matches(u) && u.pixelDistanceCenter(goal.center) < 32 * 6)
        )
        .headOption
      // In a finished fortress they go in whatever the army is doing: they must not fly home because it is away for the
      // moment
      val go =
        !overWater(goal) && ready && (letGo || escortAtOnce ||
          strong && fortressCannons >= early.getOrElse(10) ||
          fortress.isEmpty && marching && (arrived || army.isEmpty)) ||
          overseas.isDefined && units.nonEmpty && units.forall(u => connected(u.pixel, goal.center)) ||
          // A worker can try on his own, again and again, whatever the army is doing
          ready && expendable(goal) && haveBase && With.units.ours.count(_.unitClass.isWorker) >= 16
      Escort(
        units,
        if (go) goal.center else haven.getOrElse(if (haveBase) With.geography.home.center else armyCenter),
        strike.filter(_ => go),
        going = go || haven.isDefined,
        route = if (!go && haven.isDefined) Vector(haven.get.tile)
        else if (escortRoute.isEmpty || staging) escortRoute else Vector(goal.center.tile)
      )
    }
    ferryOver(goals.filter(g =>
      overWater(g) && ready && (!open.flatten.exists(_.kind == "destroy") || together)
    )) // "together": he has to be there while the others destroy it
    val heading  = sent.filter(_.going)
    val awaiting = scripted
      .map(goal =>
        Escort(
          With.units.ours.filter(goal.matches(_)).toVector,
          goal.center,
          going = true,
          route = Vector(goal.center.tile)
        )
      )
      .filter(_.units.nonEmpty)
    With.blackboard.escorts.set(awaiting ++ heading ++
      sent.filterNot(e => e.going || heading.exists(_.units.exists(e.units.contains))) ++
      With.units.ours
        .filter(u =>
          precious(u) && keepOut(u) && !escorted(u) && !awaited(u) && !ordered(u) && !Raid.takes(u)
        )
        .toVector
        .map(u => {
          // Alone with the last enemy on such an island there is nobody else to do it
          def near(enemy: UnitInfo) =
            enemy.visible && !enemy.invincible && enemy.pixelDistanceCenter(u) < 32 * 12 &&
              open.flatten.exists(d => d.kind == "destroy" && d.matches(enemy))
          val duel =
            if (haveBase && With.self.isZerg && apart(u.pixel, With.geography.home.center))
              With.units.enemy.find(near)
            else None
          if (haven.isDefined) Escort(Seq(u), haven.get, going = true, route = Vector(haven.get.tile))
          else
            Escort(
              Seq(u),
              if (haveBase) shelter(u) else armyCenter,
              duel,
              going = Campaign.movingTo.isDefined,
              route = Campaign.movingTo.map(_.tile).toVector
            )
        }))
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
    // play.py prints this at once, before a whole game is spent on such a goal: it needs flyers or drops
    val apart = plans.flatMap(_.flatMap(g =>
      g.tiles.map(_.center).filterNot(reachable).map(p => s"${g.kind} ${p.tile}")
    )).distinct
    if (apart.nonEmpty)
      With.logger.debug(f"CAMPAIGN NOT REACHED ON FOOT, ${apart.size} places: ${apart.mkString(", ")}")
    // The walkable cells, for tools that check routes away from the game
    With.logger.debug("WALKMAP " + (0 until 4 * With.mapTileHeight)
      .map(y =>
        (0 until 4 * With.mapTileWidth)
          .grouped(4)
          .map(_.foldLeft(0)((bits, x) => 2 * bits + (if (With.game.isWalkable(x, y)) 1 else 0)).toHexString)
          .mkString
      )
      .mkString(" "))
    With.logger.debug("BUILDMAP " + (0 until With.mapTileHeight)
      .map(y => (0 until With.mapTileWidth).map(x => if (With.game.isBuildable(x, y)) "." else "#").mkString)
      .mkString(" "))
    With.geography.bases.foreach(base => {
      val geysers = base.gas.map(_.tileTopLeft).mkString(" ")
      val stray   = if (base.strayGas.isEmpty) "" else ", in another region " + base.strayGas.mkString(" ")
      With.logger.debug(
        f"CAMPAIGN base ${base.townHallTile} ${base.owner}: ${base.minerals.size} patches, " +
          f"${base.mineralsLeft}m, geysers $geysers$stray"
      )
    })
    stops.foreach(stop => path("stop", stop.center))
    rescueUnits.foreach(friend => path("friend " + friend._1, friend._2.center))
    rescueBases.foreach(base => path("friendly base", base.center))
  }

  private var marching = false
  // Two ways to say how many set out. "army" goes with "retreat" and stays as it is; "marchAt" grows after each defeat,
  // and "neverBelow" keeps a stalled army at home. A plan should use one or the other; "army" wins if both are there.
  private def wanted = muster.orElse(marchAt).getOrElse(if (holdScreen) 24 else 50)
  private var needed = wanted

  /** The plan was changed in the middle of the game (Branch.scala). What is read with "def" above has changed already.
    */
  override def planChanged(): Unit = {
    needed = wanted
    if (mass < needed) marching = false
  }

  /** After each army that came home beaten, the next is so many times larger. */
  private def learn: Double =
    plan.flatMap(p => Option(p.at("learn"))).map(_.asDouble.doubleValue).getOrElse(1.0)

  /** Once we have a base, fill in what an "auto" plan leaves open. */
  private def planForBase(): Unit =
    if (planning && haveBase && With.frame > 48 && (!overseas.isDefined || With.frame > 480)) {
      planning = false
      val filled = plan.getOrElse(Json.`object`())
      AutoPlan.fill(
        brief,
        filled,
        hold = holding,
        goals = chosen.headOption.toVector.flatten.flatMap(_.places),
        protect = precious
      )
      plan = Some(filled)
      orders = StandingOrder.read(plan)
      production = Production.read(plan)
      conquer = Goal.tiles(filled.at("conquer")).filterNot(conquered.contains)
      Campaign.clearWays(filled)
      planChanged()
    }

  /** Friends may bring buildings that the mission does not let us build, and all they lead to. */
  private var could             = -1
  private def planAgain(): Unit =
    if (
      auto && With.self.isTerran && !planning && haveBase &&
      !given.exists(_.has("production")) && With.frame % 240 == 0
    ) {
      val can = ProxyBwapi.UnitClasses.UnitClasses.all.count(u =>
        u.bwapiType.getRace == bwapi.Race.Terran && Campaign.canMake(u)
      )
      if (could >= 0 && can != could) plan.foreach(p => {
        p.delAt("production")
        planning = true
        With.logger.debug(f"CAMPAIGN can make $can kinds of things now, before $could")
      })
      could = can
    }

  /** The largest the army has been since it last came home, and when it became so. */
  private var biggest = 0
  private var grownAt = 0

  /** When the army was last out, and how many set out with it. */
  private var marchedAt               = -10000
  private var setOut                  = 0
  private var lastGoal: Option[Pixel] = None

  /** While somebody is left to run it, the route comes before everything else. */
  private var ranAt = 0

  /** Who has come to the end of the route has done his part, whatever becomes of him there. */
  private var arrived = false

  /** From "lead": [[[x,y],[x,y]],...], where the runners wait and how far the others go ahead. Only with "follow". */
  private val leads: Vector[(Tile, Tile)] = plan
    .filter(_.has("lead"))
    .map(_.at("lead").asJsonList.asScala
      .map(pair => {
        val tiles = Goal.tiles(pair)
        (tiles(0), tiles(1))
      })
      .toVector)
    .getOrElse(Vector.empty)

  private val led       = new mutable.HashSet[(Tile, Tile)]
  private val leadSince = new mutable.HashMap[(Tile, Tile), Int]

  /** "behind": N, only with "follow". The others clear the route point by point, and the runners stay N points behind
    * them.
    */
  private val behind: Int = number("behind").getOrElse(0)

  /** "pause": points where they wait for quiet and for their shields. At all others they go straight on, as Nydus
    * Canals send new Zerglings for ever.
    */
  private val pause: Set[Tile] =
    plan.filter(_.has("pause")).map(p => Goal.tiles(p.at("pause")).toSet).getOrElse(Set.empty)

  /** "dash": [[[x,y],[x,y]],...]: from the first of these points straight to the second, where friends need them at
    * once.
    */
  private val dashes: Map[Tile, Tile] = plan.filter(_.has("dash"))
    .map(_.at("dash").asJsonList.asScala.map { d =>
      val ends = Goal.tiles(d)
      (ends(0), ends(1))
    }.toMap)
    .getOrElse(Map.empty)

  private var front      = -1
  private var frontSince = 0
  private var thereSince = 0
  private var frontAsked = 0

  /** Which place of the route the runners wait at. */
  private var heldAt = 0

  /** "band": the frame from which it holds, for Terran with "follow" and "behind". Those who clear the way are led by
    * TacticRun: straight on, shooting at what they meet. As a squad they would turn back at each trap while the runner
    * waits.
    */
  private def banded: Boolean = plan.exists(_.has("band")) && With.frame >= bandFrom
  private val bandFrom: Int   = plan.filter(_.has("band")).map(_.at("band").asInteger.intValue).getOrElse(0)
  private var band: Set[FriendlyUnitInfo] = Set.empty

  /** "then": [[x,y],...]: once the runner has arrived and left us, everybody goes this way together, point by point.
    * Strung out they would die one by one.
    */
  private val onward: Vector[Tile] =
    plan.filter(_.has("then")).map(p => Goal.tiles(p.at("then"))).getOrElse(Vector.empty)

  private var upTo             = 0
  private var upSince          = -1
  private def goOnward(): Unit = {
    band = With.units.ours.filter(u =>
      u.complete && u.unitClass.canMove && !u.unitClass.isBuilding && !u.unitClass.isWorker && !u.flying &&
        !ordered(u)
    ).toSet
    if (upSince < 0) {
      upSince = With.frame
      With.logger.debug(f"CAMPAIGN ${band.size} go on without the runner")
    }
    val near = band.count(_.pixelDistanceCenter(onward(upTo).center) < 32 * 6)
    // Traps are shot at in passing
    val foes = With.units.enemy.exists(e =>
      e.visible && !e.flying && !e.invincible && e.canAttackGround &&
        !e.unitClass.toString.contains("Trap") && band.exists(_.pixelDistanceCenter(e) < 32 * 8)
    )
    if (
      upTo < onward.size - 1 && band.nonEmpty &&
      (near * 4 >= band.size * 3 && !foes || near > 0 && With.framesSince(upSince) > 24 * 15)
    ) {
      upTo += 1
      upSince = With.frame
      With.logger.debug(f"CAMPAIGN ${band.size} go on to ${onward(upTo)}, $near of them were there")
    }
    With.blackboard.run.set(Some(Run(
      Set.empty,
      Vector(onward(upTo)),
      Set.empty,
      Set.empty,
      band = band,
      front = Some(onward(upTo))
    )))
    status("Going on without the runner")
  }

  /** The point the others are to clear now. They go on once most of them are there, nobody shoots any more, and their
    * shields are back or a minute is over.
    */
  private def nextFront(route: Vector[Tile], others: Seq[FriendlyUnitInfo]): Tile = {
    // There was nobody for a while: the next band begins where it stands
    if (With.self.isTerran && With.framesSince(frontAsked) > 240) front = -1
    frontAsked = With.frame
    val place = if (front < 0) null else route(front)
    val there =
      front >= 0 && others.count(_.pixelDistanceCenter(place.center) < 32 * 6) * 2 > others.size
    val quiet = !With.units.enemy.exists(e =>
      e.visible && !e.flying && !e.unitClass.isWorker &&
        (e.unitClass.attacksGround || e.unitClass.isStaticDefense) &&
        others.exists(_.pixelDistanceCenter(e) < 32 * 9)
    )
    if (!there || !quiet) thereSince = With.frame
    val rested = others.map(_.shieldPoints).sum >= others.map(_.unitClass.maxShields).sum * 3 / 4 ||
      With.framesSince(thereSince) > 24 * 60
    // One who is healed or refills his energy far behind is waited for: he helps from under his cloak
    def runnersNear = With.units.ours.filter(u => running.exists(_.takes(u))).forall(u =>
      route.indices.minBy(i => u.pixelDistanceCenter(route(i).center)) >= heldAt - 1
    )
    if (With.self.isTerran && front >= 0 && !runnersNear) {
      frontSince = With.frame
      return route(front)
    }
    val patience = 24 * (if (pause.contains(place)) 150 else 60)
    if (
      front < 0 || there && (quiet && rested || !pause.contains(place)) ||
      With.framesSince(frontSince) > patience
    ) {
      val dash  = dashes.get(place).map(route.indexOf(_)).filter(_ > front)
      val from  = front
      def first = if (With.self.isTerran) Math.max(behind, Economy.nearestOn(route, others)) else behind
      front = Math.min(route.size - 1, if (front < 0) first else dash.getOrElse(front + 1))
      // The runners stay where a dash begins
      heldAt = if (from >= 0 && front > from + 1) from else Math.max(0, front - behind)
      frontSince = With.frame
      With.logger.debug(f"CAMPAIGN ${others.size} clear the way to ${route(front)}")
    }
    route(front)
  }

  /** "convoy", with "lead": the others walk the runners' route too, stopping for nobody. First they gather where the
    * runners wait; then they go ahead together, and fight only near the place they were sent to. Left to the usual
    * squads they do not get past the first camp.
    */
  private var convoy: Vector[FriendlyUnitInfo] = Vector.empty
  private val setOff                           = new mutable.HashSet[(Tile, Tile)]

  /** "hurry": places where the others set off after twenty seconds, however hurt they are, because more of the enemy
    * keep coming there.
    */
  private lazy val hurry: Vector[Tile] = plan.map(p => Goal.tiles(p.at("hurry"))).getOrElse(Vector.empty)

  private def walkTogether(
      r: Run,
      others: Vector[FriendlyUnitInfo],
      lead: Option[(Tile, Tile)],
      runner: Option[FriendlyUnitInfo]
  ): Unit = {
    lead.filterNot(setOff.contains).foreach(l => {
      def there = others.forall(u =>
        u.pixelDistanceCenter(l._1.center) < 32 * 7 && u.shieldPoints >= u.unitClass.maxShields * 0.9
      )
      // Shields come back for nothing where it is quiet
      if (
        With.framesSince(leadSince(l)) > 24 * (if (hurry.contains(l._1)) 20 else 400) ||
        !hurry.contains(l._1) && With.framesSince(leadSince(l)) > 24 * 10 && there
      ) {
        setOff += l
        leadSince(l) = With.frame
        With.logger.debug(
          f"CAMPAIGN ${others.count(_.pixelDistanceCenter(l._1.center) < 32 * 7)} of ${others.size} set off together to ${l._2}"
        )
      }
    })
    val to = lead.map(l => (if (setOff.contains(l)) l._2 else l._1).center).orElse(runner.map(_.pixel))
    to.foreach(at => {
      val last = r.route.indices.minBy(i => r.route(i).center.pixelDistance(at))
      convoy = others.filter(_.pixelDistanceCenter(at) > 32 * (if (lead.exists(setOff.contains)) 9 else 6))
      With.blackboard.escorts.set(With.blackboard.escorts() ++ convoy.map(u =>
        Escort(Seq(u), at, going = true, route = r.route.take(last + 1), attack = plan.exists(_.has("march")))
      ))
      goTo(at, boldness = 3.0)
      With.blackboard.pressOn.set(true)
    })
  }

  /** The same, looked up once a frame: keepOut asks it for every unit several times, and with a large army that is
    * slow.
    */
  private def runningNow: Option[Run] = {
    if (ranFrame != With.frame) {
      ranFrame = With.frame
      ranNow = running
    }
    ranNow
  }

  private var ranFrame            = -1
  private var ranNow: Option[Run] = None

  private def running: Option[Run] = run.filter(route =>
    !foundBase && !toured && !(With.self.isTerran && arrived && haveBase) &&
      With.units.ours.exists(u => route.takes(u) && !u.bwapiUnit.isHallucination)
  )

  /** A worker who carried something past everybody it should win over has done his part, and the others can begin to
    * build.
    */
  private def toured: Boolean = arrived && run.exists(r =>
    r.kinds.forall(k => ProxyBwapi.UnitClasses.UnitClasses.get(UnitType.valueOf(k)).isWorker)
  )

  /** A run that was to fetch us a base is over when we have one. */
  private def foundBase: Boolean = haveBase && rescueBases.nonEmpty

  /** Before the workers and Pylons, which would book the starting money for minutes ahead. */
  override def executeBuild(): Unit = {
    // Each town hall turns out two units while an Overlord grows
    if (With.self.isZerg && haveBase && units(IsWorker) >= 3) buildOverlords()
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

  private def buildOverlords(): Unit = {
    val growing = With.units.ours.count(u => Zerg.Egg(u) && u.buildType == Zerg.Overlord)
    val halls   = With.units.ours.count(u => IsHatchlike(u) && u.openForBusiness)
    val short   = With.self.supplyTotal200 + 8 * growing - With.self.supplyUsed200 <=
      2 * halls + (if (With.self.supplyUsed200 >= 30) 2 else -1)
    if (With.self.supplyTotal200 < 200 && short)
      get(With.units.ours.count(Zerg.Overlord) + growing + 1, Zerg.Overlord)
  }

  /** The town halls we had last time; since when the money for another has been there; until when not to ask again. */
  private var hallsBefore, affordable, waitUntil = 0

  /** Asked for before the army, which would take all the money. Once the workers have nearly filled the bases we have,
    * the next one is what makes more of everything; some army must be there to hold it.
    */
  private def expand(): Unit =
    if (!holding && !(haveBase && production.exists(p => p.oneBase || miningBases >= p.basesMost))) {
      val guards = if (With.self.isProtoss) army.count(_.unitClass.isProtoss) else mass
      // The usual buildings for an army come first
      val settled =
        if (With.self.isProtoss)
          (units(Protoss.Gateway) >= 2 || minerals >= 700) &&
          (have(Protoss.CyberneticsCore) || !Campaign.canMake(Protoss.Dragoon)) // The Core first
        else if (With.self.isZerg)
          have(Zerg.HydraliskDen) || have(Zerg.Lair) || !Campaign.canMake(Zerg.Hydralisk) || minerals >= 700
        else units(Terran.Barracks, Terran.Factory) >= 2 || minerals >= 700
      val halls = if (With.self.isZerg) units(IsHatchlike) else units(With.self.townHallClass)
      // A base with little left to mine counts as gone already: the next takes minutes to pay
      val dry = With.geography.ourMiningBases.count(_.mineralsLeft < 4000)
      // For Zerg a second base is also the second source of larvae, and comes early
      val crowded =
        if (With.self.isZerg && miningBases < 2) units(IsWorker) >= 12 && have(Zerg.SpawningPool)
        else units(IsWorker) >= 15 * miningBases && guards >= 6 && settled
      // The builder for a third, out in the open, tends to die on the way, and 400 minerals wait for it: only with a
      // big army
      val gasUnit =
        if (With.self.isZerg) Zerg.Hydralisk else if (With.self.isTerran) Terran.Goliath else Protoss.Dragoon
      val gasless = miningBases >= 2 && Campaign.canMake(gasUnit) && gas < 400 &&
        !With.geography.ourBases.exists(_.gas.nonEmpty)
      // One at a time, unless rich: each keeps 400 minerals from the army
      val founding =
        With.units.ours.exists(u => u.unitClass.isTownHall && !u.openForBusiness) && minerals < 600
      // Minerals to spare and no gas: another base is worth its 300 for the geyser alone
      val starved = production.forall(!_.hoard) && With.self.isZerg && minerals > 800 && gas < 200
      val bases   =
        if (founding) 1
        else Maff.vmax(
          if (
            starved || clearSites && miningBases < 4 && units(IsWorker) >= 14 * miningBases && guards >= 8 &&
            settled
          ) miningBases + 1
          else 1,
          if (mass > 35) 3 else if (marching || guards > 12) 2 else 1,
          if (gasless) 3 else if (crowded) 2 else 1,
          if (dry > 0 && guards >= 6) miningBases + 1 else 1
        )
      // A builder that cannot get there would keep 400 minerals waiting for ever: after a minute, spend them on
      // something else for two. Without a site the minute does not run, or a base just cleared would wait out the two
      // for nothing. Nor does it run while we have as many as we want, or the wait would begin before a base is asked
      // for at all
      if (
        bases <= (if (With.self.isProtoss) 1 else Math.max(1, miningBases)) || halls != hallsBefore ||
        With.geography.sitesOurs.isEmpty
      ) affordable = 0
      hallsBefore = halls
      if (affordable == 0 && minerals >= 400 && With.geography.sitesOurs.nonEmpty && With.frame >= waitUntil)
        affordable = With.frame
      // One who is well on the way gets as long again: the next site can be a hundred tiles off
      lazy val coming = With.tactics.produce.queue.exists {
        case job: ProduceBuilding => job.buildingClass.isTownHall && job.builder.exists(b =>
            job.desiredTile.exists(_.center.pixelDistance(b.pixel) < 32 * 90) &&
              (b.bwapiUnit.isMoving || With.self.isZerg)
          )
        case _ => false
      }
      if (affordable > 0 && With.framesSince(affordable) > 24 * (if (coming) 120 else 60)) {
        affordable = 0
        waitUntil = With.frame + 24 * 120
        logNoNewBase()
      }
      if (bases > miningBases && With.geography.sitesOurs.isEmpty) Economy.explainSites()
      if (With.self.isZerg && minerals > 600 && With.frame % 480 < 6) With.logger.debug(
        f"CAMPAIGN bases: want $bases, mine at $miningBases, sites ${With.geography.sitesOurs.map(_.townHallTile).mkString(" ")}, wait ${waitUntil - With.frame}, founding $founding, dry $dry, asked ${With.tactics.produce.queue.collect {
            case job: ProduceBuilding if job.buildingClass.isTownHall =>
              f"at ${job.desiredTile} by ${job.builder.map(_.tile)}"
          }.mkString(", ")}"
      )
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

  ////////////////
  // New ground //
  ////////////////

  /** Workers, no town hall, and the enemy on every site: the army the mission gave us takes the site with the fewest
    * guards at once. Waiting makes us no stronger. What guards it is what the mission put there.
    */
  private lazy val seizable: Vector[Base] = {
    def near(x: Int, y: Int, base: Base) =
      Tile(x, y).center.pixelDistance(base.townHallArea.center) < 32 * 14

    val defences = Seq(
      UnitType.Zerg_Sunken_Colony,
      UnitType.Protoss_Photon_Cannon,
      UnitType.Terran_Bunker
    ).map(_.id)

    def guards(base: Base): Int = {
      val sleeping = Option(brief.at("sleepers"))
        .filter(_.isArray)
        .map(_.asJsonList.asScala.count(u => near(u.at(0).asInteger / 32, u.at(1).asInteger / 32, base)))
        .getOrElse(0)
      sleeping + 4 * brief.at("enemyBuildings").asJsonList.asScala.count(e =>
        defences.contains(e.at("unit").asInteger.intValue) &&
          near(e.at("tile").at(0).asInteger, e.at("tile").at(1).asInteger, base)
      )
    }

    val all = With.geography.bases
      .filter(base => base.mineralsLeft >= 3000 && reachable(base.heart.center))
      .map(base => (base, guards(base)))
      .toVector
      // The workers have to walk there too
      .sortBy { case (base, strength) =>
        (if (Economy.seize.exists(_.pixelDistance(base.townHallTile) < 32 * 8)) -1000 else 0) +
          strength + armyCenter.groundPixels(base.heart.center) / 256
      }
    With.logger.debug(
      "CAMPAIGN no free site for a town hall; the enemy's by strength: " +
        all.map { case (base, strength) => base.townHallTile + " guards " + strength }.mkString(", ")
    )
    all.map(_._1)
  }

  /** Where an army stands that guards a base site: on the site itself it would be in the builder's way. */
  private def beside(base: Base): Pixel = base.townHallArea.center
    .project(
      Maff.centroid(base.minerals.map(_.pixel)),
      -32 * (if (With.self.isZerg && army.size > 20) 12 else 7)
    )
    .walkableTile
    .center // A large army seven tiles off would still cover it

  /** Once begun, the army stays there until the town hall is begun too. */
  private var seizing = false

  private def settleByForce(): Unit = seizable.headOption.foreach(base => {
    seizing = true
    status("Clearing " + base.townHallTile + " for a first base")
    val hall = base.townHallArea.center
    val left = enemyBuildings
      .map(_.center)
      .filter(place =>
        place.pixelDistance(hall) < 32 * 14 && (
          !place.tile.visible || With.units.enemy.exists(u =>
            IsBuilding(u) && u.likelyStillThere && u.pixelDistanceCenter(place) < 96
          )
        )
      )
    goTo(Maff.minBy(left)(_.pixelDistance(hall)).getOrElse(beside(base)), boldness = 2.0)
    if (With.frame % 240 < 6) logSettling(left.size)
  })

  private def logSettling(left: Int): Unit = {
    val sites   = With.geography.sitesOurs.map(_.townHallTile).mkString(" ")
    val workers = With.units.ours
      .filter(_.unitClass.isWorker)
      .map(u => u.tile + " " + u.order)
      .mkString(", ")
    val asked = With.tactics.produce.queue
      .collect { case job: ProduceBuilding =>
        job.buildingClass + " at " + job.desiredTile + " by " + job.builder.map(_.tile) +
          " needed " + job.needBuilder + " due in " + job.expectedFrames
      }
      .mkString(", ")
    With.logger.debug(
      "CAMPAIGN settling: " + left + " buildings left, sites " + sites + "; workers " + workers +
        "; asked " + asked
    )
  }

  /** A place for our next base where only units of the enemy stand, no buildings. While the army grows it clears that
    * place and stays until the town hall is there. Not for Protoss, whose plans are made for play without this.
    */
  private var outpost: Option[Base] = None

  /** Time is all this mission asks for. Whoever leaves the base only makes it weaker. Not for Protoss, whose plans are
    * made for play without this.
    */
  private def holding: Boolean =
    !With.self.isProtoss && haveBase && chosen.exists(_.nonEmpty) && chosen.forall(_.forall(_.kind == "wait"))

  private lazy val sleepers: Vector[(Tile, Int)] =
    Option(brief.at("sleepers")).filter(_.isArray).map(_.asJsonList.asScala.map(u =>
      (Tile(u.at(0).asInteger / 32, u.at(1).asInteger / 32), u.at(2).asInteger.intValue)
    ).toVector).getOrElse(Vector.empty)

  /** Fighters the mission put near a place, where we have not looked yet. What we have not seen is easily taken for
    * nothing.
    */
  private def unseen(base: Base): Int = {
    val to = base.townHallArea.center
    sleepers.filter(s => s._1.lastSeen <= 0 && s._1.center.pixelDistance(to) < 32 * 15).map(s =>
      UnitType.values()(s._2) match {
        case UnitType.Terran_Battlecruiser | UnitType.Protoss_Carrier                     => 10
        case UnitType.Terran_Siege_Tank_Siege_Mode | UnitType.Terran_Siege_Tank_Tank_Mode => 4
        case _                                                                            => 1
      }
    ).sum
  }

  /** From "clearSites" in the plan: the army that grows for a list of conquests takes the next base site first,
    * a long way off too.
    */
  private lazy val clearSites: Boolean = plan.exists(_.has("clearSites"))

  private def seekOutpost(): Unit = if (!holding) {
    def foes(base: Base) = With.units.enemy.filter(u =>
      !u.unitClass.isBuilding && !u.unitClass.isWorker && u.likelyStillThere &&
        u.pixelDistanceCenter(base.townHallArea.center) < 32 * 15
    )

    def ours   = Campaign.strength(army)
    val before = outpost
    outpost = outpost.filter(base => base.owner.isNeutral && ours > Campaign.strength(foes(base)))
    val wanted = (
      !With.self.isProtoss
        && (nextConquest.isEmpty || clearSites && !marching)
        && production.forall(p => p.expand && miningBases < p.basesMost)
        && mass >= (if (clearSites && miningBases > 1) 12 else 7)
        && With.geography.sitesOurs.isEmpty
        && (miningBases < 2 || miningBases < 4 && clearSites ||
          With.geography.ourMiningBases.exists(_.mineralsLeft < 4000))
    )
    if (outpost.isEmpty && wanted) {
      val free = With.geography.neutralBases.filter(base =>
        base.mineralsLeft >= 3000
          // Else the army would wait there for ever
          && (!clearSites || Macro.Facts.MacroFacts.isMiningBase(base) && Economy.settleable(base))
          // Asked the other way round, the answer for an island can be a distance
          && connected(Economy.foot(base).center, With.geography.home.center)
          // Beyond the second base only the neighbourhood: an army that should grow at home must not be spent on a site
          // deep in enemy land
          && (miningBases < 2 || With.geography.ourMiningBases.exists(own =>
            Economy.foot(own).groundPixels(Economy.foot(base)) < 32 * (if (clearSites) 115 else 48)
          ))
          && !enemyBuildings.exists(_.center.pixelDistance(base.townHallArea.center) < 32 * 8)
          && ours > 1.5 * Campaign.strength(foes(base))
          && (!With.self.isTerran || army.size >= 3 * unseen(base))
      )
      outpost = Maff.minBy(free)(Economy.foot(_).center.groundPixels(With.geography.home.center))
    }
    Economy.guarded = outpost.filter(_ => !marching)
    if (outpost != before) {
      val what = outpost
        .map(base =>
          "clears " + base.townHallTile + ", strength " + ours.toInt + " against " +
            Campaign.strength(foes(base)).toInt
        )
        .getOrElse("no more")
      With.logger.debug("CAMPAIGN outpost: " + what + ", army of " + mass)
    }
  }

  /////////////
  // Larvae  //
  /////////////

  /** Larvae become Drones or fighters. So the steps, which say how many Drones to have before what, are asked for
    * before the Drones that fill the bases, and new bases before both.
    */
  private def larvaeFirst: Boolean = With.self.isZerg && haveBase && running.forall(_.after.nonEmpty)

  private var attackedAt = -10000

  /** Not by the lone Marine or two who stand about near the place since the mission began: Zerglings made against them
    * cost the Drones that the base needs.
    */
  private def threatened: Boolean = {
    def near(units: Iterable[ProxyBwapi.UnitInfo.UnitInfo]) = Campaign.strength(units.filter(u =>
      u.visible && With.geography.ourMiningBases.exists(_.townHall.exists(_.pixelDistanceCenter(u) < 32 * 20))
    ))
    near(With.units.enemy) > 0.5 * near(With.units.ours)
  }

  /** With the enemy at one of our town halls and few to meet him, larvae become fighters before anything else: he kills
    * Drones faster than they hatch.
    */
  private def defendFirst(): Unit = {
    val attacked = With.units.enemy.exists(e =>
      e.visible && !e.unitClass.isWorker && !e.unitClass.isBuilding && e.canAttackGround &&
        With.geography.ourMiningBases.exists(_.townHall.exists(_.pixelDistanceCenter(e) < 32 * 20))
    )
    if (attacked && threatened && !Production.early) attackedAt = With.frame
    // All fighters count, also those at posts and under orders
    def fighters = With.units.ours.filter(IsWarrior(_)).map(_.unitClass.supplyRequired400).sum / 4
    if (With.framesSince(attackedAt) < 24 * 60 && fighters < 12) {
      if (have(Zerg.Spire) && gas >= 100 && Campaign.canMake(Zerg.Mutalisk)) {
        get(units(Zerg.Mutalisk) + 3, Zerg.Mutalisk)
        return
      }
      val hydras = have(Zerg.HydraliskDen) && gas >= 25 && Campaign.canMake(Zerg.Hydralisk)
      if (hydras) get(units(Zerg.Hydralisk) + 3, Zerg.Hydralisk)
      else if (have(Zerg.SpawningPool)) get(units(Zerg.Zergling) + 4, Zerg.Zergling)
    }
  }

  override def doWorkers(): Unit = {
    askGoalBuildings()
    if (larvaeFirst) {
      defendFirst()
      if (production.forall(_.expand)) expand()
      production.foreach(_.askSteps(this))
    }
    // Money that no larva is there to spend: more Hatcheries
    if (
      With.self.isZerg && haveBase && production.exists(p =>
        !p.hoard && !p.baseFirst(this)
      ) && minerals > 700 && units(Zerg.Larva) < 3 && units(IsWorker) >= 16 &&
      units(IsHatchlike) < 9 && !With.units.ours.exists(u =>
        Zerg.Hatchery(u) && !u.complete && u.remainingCompletionFrames > 600
      )
    ) fillMacroHatches(With.units.ours.count(Zerg.Hatchery(_)) + 1)
    val most = production.flatMap(_.probes)
    if (With.self.isZerg) pumpWorkers(
      maximumTotal = most.getOrElse(45),
      maximumConcurrently = 2 * Math.max(1, units(IsHatchlike))
    )
    else if (most.isDefined) pumpWorkers(maximumTotal = most.get)
    else super.doWorkers()
  }

  /** With a goal left, never stand still: when nothing has got better for "patience" seconds, try the next idea, and
    * say which. Better means: an enemy building fell, a place was taken, the army or the workers grew, or the army got
    * nearer to where it is going.
    */
  private def patience: Int = number("patience").getOrElse(if (auto) 180 else 0)
  private var betterAt, ideas, razed, taken, mostArmy, mostWorkers = 0
  private var closest                                              = Double.MaxValue
  private var bold                                                 = 1.0
  private var aim                                                  = Pixel(0, 0)
  private var wasMarching                                          = false
  private def newIdea(goal: => Pixel): Unit                        =
    if (
      patience > 0 && With.frame % 24 < 6 &&
      // Holding it is the gain, so "go home and grow" would be a loss
      !(fortress.isDefined && conquer.forall(conquered.contains))
    ) {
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
      val better = won || mass > mostArmy + 1 || units(IsWorker) > mostWorkers || near < closest - 32 * 6
      if (better || betterAt == 0) {
        betterAt = With.frame
        razed = fell
        taken = took
        mostArmy = mass
        mostWorkers = units(IsWorker)
        closest = near
        if (won) bold = 1.0 // An idea that works is kept until something falls
      } else if (With.framesSince(betterAt) > 24 * patience) {
        val idea = nextIdea()
        // A base we left counts as taken, but leaving it is no gain
        ideas += 1
        betterAt = With.frame
        closest = near
        mostArmy = mass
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
    else if (!marching && mass >= Math.max(12, if (muster.isDefined) retreat else (needed * 3 + 9) / 10)) {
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
      biggest = mass
      grownAt = With.frame
      needed = Math.min(80, Math.max(needed, mass + 10))
      s"go home and grow to $needed"
    } else "nothing but build" // Too few to do anything else

  private var dropping = false

  /** The drop comes when the army is as large as it asks for, or can grow no more, and this side of the water is ours.
    */
  private def dropDue: Boolean = drop.exists(d => {
    def large = mass >= d.after || With.self.supplyUsed200 >= 185 ||
      mass >= d.after / 2 && With.geography.ourMiningBases.forall(_.mineralsLeft < 2000)
    def homeless = !haveBase && !(With.self.isTerran && plan.exists(_.has("runners")) && !arrived)
    if (!dropping && (homeless || d.after == 0 || nextConquest.isEmpty && large)) {
      dropping = true
      With.logger.debug(f"CAMPAIGN time for the drop, with an army of $mass")
    }
    dropping
  })

  override protected def homework(): Unit = if (production.isEmpty) super.homework()
  else {
    if (production.forall(_.expand)) expand()
    production.foreach(_.request(this))
  }

  /** The runners wait at the places of "lead" while the others go ahead, until these have come through, are dead, or
    * two and a half minutes are over.
    */
  private def follow(): Unit = {
    // Those who walk along are kept out of the army
    val others = (army ++ convoy.filter(_.alive) ++ band.filter(u => u.alive && !ordered(u))).distinct
      .filterNot(u => running.exists(_.takes(u)))
      .toVector
    val runner = With.units.ours.find(u => running.exists(_.takes(u)))
    val now    = leads.find(lead =>
      !led.contains(lead) && runner.exists(_.pixelDistanceCenter(lead._1.center) < 32 * 4)
    )
    now.foreach(lead => {
      leadSince.getOrElseUpdate(
        lead, {
          With.logger.debug(f"CAMPAIGN ${others.size} go ahead to ${lead._2}")
          With.frame
        }
      )
      val since   = With.framesSince(leadSince(lead))
      val through = others.count(_.pixelDistanceCenter(lead._2.center) < 32 * 8)
      // Friends met there become ours a moment later
      def contested = With.units.enemy.exists(e =>
        e.visible && e.canAttackGround && e.pixelDistanceCenter(lead._2.center) < 32 * 9
      )
      if (
        others.isEmpty && since > 24 * 10 ||
        since > 24 * (if (plan.exists(_.has("convoy")) && !setOff.contains(lead)) 500 else 150) ||
        through * 2 > Math.max(1, others.size) && !contested
      ) {
        led += lead
        With.logger.debug(f"CAMPAIGN the way to ${lead._2} is as clear as it gets, ${others.size} left")
      }
    })
    val lead = now.filterNot(led.contains)
    With.blackboard.run.set(running.map(_.copy(hold = lead.map(_._1))))
    if (behind > 0 && others.nonEmpty) running.foreach(route => {
      val goal = nextFront(route.route, others)
      With.blackboard.run.set(Some(route.copy(
        hold = Some(route.route(heldAt)),
        band = if (banded) others.toSet else Set.empty,
        front = Some(goal)
      )))
      if (banded) band = others.toSet else goTo(goal.center, boldness = 3.0, patienceSeconds = 10)
    })
    else if (others.nonEmpty && plan.exists(_.has("convoy")) && (lead.isDefined || led.nonEmpty))
      walkTogether(running.get, others, lead, runner)
    else if (others.nonEmpty)
      lead.map(_._2.center).orElse(runner.map(_.pixel)).foreach(goTo(_, boldness = 3.0))
  }

  override def executeMain(): Unit = {
    Campaign.planned()
    describePaths()
    Raid.update(raids, army.size)
    With.blackboard.raid.set(raids.lift(Raid.index))
    With.blackboard.orders.set(orders)
    prepareSiege()
    if (running.isDefined) ranAt = With.frame
    arrived ||= running.exists(route =>
      With.units.ours.exists(u => route.takes(u) && u.pixelDistanceCenter(route.route.last.center) < 32 * 4)
    )
    if (run.isDefined && ranAt > 0 && !arrived && !foundBase && With.framesSince(ranAt) > 240) {
      // Trying again is quicker than playing on without them
      With.logger.debug("CAMPAIGN gives up: no runner is left")
      With.game.leaveGame()
    }
    if (arrived && running.isEmpty && onward.nonEmpty) { goOnward(); return }
    if (running.isDefined) {
      launchRun()
      // Those who wait for the army need one, so the rest of the mission goes on
      if (!haveBase || running.forall(_.after.isEmpty)) return
    }
    overseas = if (haveBase) Some(destination).filterNot(connected(With.geography.home.center, _)) else None
    raiseFortress()
    val fort = arming
    if (running.isEmpty) escort((marching || !haveBase) && !fort)
    carryThings()
    // A band of rescuers has nobody to spare
    if (haveBase || !With.self.isZerg) keepPosts()
    planAgain()
    planForBase()
    With.blackboard.guardNear.set(haveBase && waitAtHome)
    if (drop.isDefined) With.blackboard.darkTemplarSquad.set(false) // They would walk off alone
    if (dropDue) {
      doDrop(drop.get, haveBase, ordered, precious, connected, guns)
      return
    }
    // A Shuttle the mission gave us will do where the limits forbid making one
    if (
      drop.isEmpty &&
      overseas.isDefined &&
      (With.self.isProtoss && Campaign.canMake(Protoss.Shuttle) ||
        Campaign.limits.usable(UnitType.Protoss_Shuttle) && With.units.existsOurs(Protoss.Shuttle))
    ) {
      crossWater()
      return
    }
    overseas = None
    // With workers but no town hall, settle where the mission put us; RequireEssentials places the town hall
    val settling = !haveBase && rescueBases.isEmpty && With.units.ours.exists(_.unitClass.isWorker)
    if (!haveBase && !settling) {
      wander()
      return
    }
    if (Campaign.landingBlocked.isDefined) {
      status("Clearing the place for the town to land")
      goTo(Campaign.landingBlocked.get, boldness = 3.0)
      return
    }
    if (settling && !With.self.isProtoss && (seizing || With.geography.sitesOurs.isEmpty)) {
      settleByForce()
      return
    }
    // The fortress has a town hall of its own to pay for
    if (!larvaeFirst && !saving && production.forall(_.expand)) expand()
    With.blackboard.guardNear.set(waitAtHome)
    if (cannons > 0 && units(Protoss.Gateway) >= 1 && army.size >= 6) {
      getWorking(1, Protoss.Forge)
      if (have(Protoss.Forge)) buildCannonsAtBases(cannons)
      if (units(Protoss.Gateway) >= 3) upgradeContinuously(Protoss.GroundDamage)
    }
    if (arming) {
      getWorking(2, Protoss.Forge)
      upgradeContinuously(Protoss.GroundDamage)
      upgradeContinuously(Protoss.GroundArmor)
    }
    if (saving) status("Saving for a Nexus")
    else if (production.isEmpty) gatewayArmy(Math.max(1, With.geography.ourBases.size) * 4)
    if (!saving) production.foreach(_.request(this))
    val size = mass
    // The way is open and the runners go: the army comes home, for on a beacon it is in their way. Before that it
    // goes for what they still wait for
    val stillAwaited =
      if (nextConquest.isEmpty) running.map(_.after.values.flatten.toVector).filter(_.nonEmpty) else None
    val barring = stillAwaited.flatMap(_.find(Economy.stands))
    decideToMarch(size, waitForRunners = stillAwaited.isDefined && barring.isEmpty)
    if (!marching && late && size >= Math.max(12, neverBelow / 2)) {
      marching = true
      With.logger.debug(f"CAMPAIGN army of $size sets out: half of the time has gone")
    }
    regather(size)
    startBanking()
    if (holding || production.exists(_.banking)) marching = false
    if (stillAwaited.isDefined) marching = barring.isDefined && size >= retreat
    if (drop.isDefined && nextConquest.isEmpty) marching = false // What is left lies beyond the water
    status(f"Army$size of $needed")
    newIdea(nextConquest.getOrElse(destination))
    seekOutpost()
    holdBaseSites()
    val friends = if (marching) None else friendsToFetch
    friends.foreach(at => {
      goTo(at, boldness = 1.5)
      status("Fetching friends")
    })
    if (fort && nextConquest.isEmpty) holdFortress()
    val siegeAt = siegeNow.flatMap(_.front)
    if (siegeAt.isDefined) marching = size >= retreat else if (siegeNow.isDefined && !late) marching = false
    if (siegeAt.isDefined && marching) goTo(siegeAt.get, boldness = 3.0)
    else if (marching && (!fort || nextConquest.isDefined)) {
      goTo(ranks(nextConquest.orElse(barring.map(_.center)).getOrElse(destination)), boldness = bold)
      if (bold >= 3.0) With.blackboard.pressOn.set(true)
    }
  }

  /** The siege and what it is to destroy. It waits at home for those who fly up with it. */
  private def prepareSiege(): Unit = {
    if (siegeNow.isDefined) {
      siege.get.targets = chosen.flatten.filter(_.kind == "destroy").flatMap(g =>
        With.units.enemy.filter(u =>
          g.matches(u) && g.owned(u) && u.likelyStillThere
        ).map(_.pixel) ++ g.tiles.map(_.center)
      )
    }
    if (drop.exists(_.beach > 0) && !dropping) siege.foreach(_.held = true)
    With.blackboard.siege.set(siegeNow)
  }

  /** The runners go along the route, whoever must live stays safe, and with "follow" the others help. */
  private def launchRun(): Unit = {
    With.blackboard.run.set(running)
    With.blackboard.escorts.set(
      With.units.ours
        .filter(u => precious(u) && With.frame > 24 * 25)
        .toVector
        .map(u => Escort(Seq(u), if (haveBase) shelter(u) else u.pixel))
    )
    // Everybody else fights where the runners are, or where they will come past next
    if (plan.exists(_.has("follow"))) follow()
    status("Running the route")
  }

  /** Without a base: defend what we have rescued, else go on to the next place. */
  private def wander(): Unit = {
    // What we rescued is attacked again, and losing it can lose the mission
    val beset = With.units.ours.filter(_.unitClass.isTownHall).flatMap(h =>
      Maff.minBy(With.units.enemy.filter(e =>
        e.likelyStillThere && !e.invincible && !e.unitClass.isBuilding && e.canAttackGround &&
          e.pixelDistanceCenter(h) < 32 * 13
      ))(_.pixelDistanceCenter(h))
    ).headOption
    if (beset.isDefined) {
      goTo(beset.get.pixel, boldness = 3.0)
      status("Defending what we rescued")
      return
    }
    val further =
      if (nextStop.isDefined) None else Maff.minBy(stops.map(_.center))(_.pixelDistance(armyCenter))
    Tunnel.to = if (With.self.isZerg) further.orElse(nextStop) else None
    // There is nothing to go back to, so be bold
    if (!rest()) goTo(
      if (rescueBases.nonEmpty) rescuePoint.get else nextStop.getOrElse(destination),
      boldness = Math.max(2.0, bold)
    )
    if (bold >= 3.0) With.blackboard.pressOn.set(true)
    newIdea(rescuePoint.filter(_ => rescueBases.nonEmpty).orElse(nextStop).getOrElse(destination))
  }

  /** Calls the army home between two far places. */
  private def regather(size: Int): Unit = {
    // One town has fallen and the next is far: those left of a great army come home first and go again in full
    // strength, instead of getting fewer from town to town while what hatches meanwhile walks after them one by one.
    // "regather" in the plan: between the places of a long list too
    if (
      muster.isDefined && (nextConquest.isEmpty ||
        plan.exists(_.has("regather"))) && !With.self.isProtoss && production.exists(_.expand)
    ) {
      val to = nextConquest.getOrElse(destination)
      if (
        marching && !late && lastGoal.exists(
          _.pixelDistance(to) > 32 * 40
        ) && size < needed * 0.85 && size >= retreat && (minerals >= 400 ||
          With.geography.ourMiningBases.exists(_.mineralsLeft > 4000))
      ) {
        marching = false
        bold = 1.0
        biggest = size
        grownAt = With.frame
        With.logger.debug(f"CAMPAIGN army of $size gathers again before ${to.tile}")
      }
      lastGoal = if (marching) Some(to) else None
    }
  }

  /** From "bankAfter" in the plan: once enough places are taken, no more marches. */
  private def startBanking(): Unit = {
    production.filter(p =>
      !p.banking && p.bankAfter.exists(conquered.size >= _) && units(IsWorker) >= 40
    ).foreach(p => {
      p.banking = true
      With.logger.debug(
        f"CAMPAIGN the bank from here on: ${conquered.size} towns taken, $minerals minerals, ${units(IsWorker)} workers, $miningBases bases"
      )
    })
  }

  /** While the army is at home it holds the ground where the next town hall goes. */
  private def holdBaseSites(): Unit = {
    // Creep out of our sight never seems to go away, and the builder wants company: stay there until the town hall
    // stands
    val unsettled =
      if (settle && !marching && nextConquest.isEmpty) With.geography.neutralBases.find(base =>
        base.mineralsLeft >= 3000 && conquered.exists(_.pixelDistance(base.townHallTile) < 32 * 8)
      )
      else None
    unsettled.foreach(base => goTo(beside(base), boldness = 2.0))
    if (!marching && unsettled.isEmpty) outpost.foreach { base =>
      val taken = With.units.enemy.exists(u =>
        !u.flying && u.likelyStillThere && u.pixelDistanceCenter(base.townHallArea.center) < 32 * 15
      )
      // On the site itself our own army would keep the Drone from building
      goTo(if (taken) base.heart.center else beside(base), boldness = 1.5)
    }
  }

  /** The army stands at the fortress, clears what is left there, or goes out to raze a base. */
  private def holdFortress(): Unit = {
    // What was out of sight when the ground was taken: a Spore Colony on the site of the Nexus, and its creep
    lazy val left = Maff.minBy(With.units.enemy.filter(u =>
      IsBuilding(u) && !u.flying && u.likelyStillThere && u.pixelDistanceCenter(fortressAt) < 32 * 15
    ).map(_.pixel))(_.pixelDistance(fortressAt))
    goTo(
      left.orElse(raid).orElse(chosen.toVector.flatten.headOption.map(outside)).getOrElse(fortressAt),
      boldness = 2.0
    )
    status(f"Building the fortress, $fortressCannons Cannons")
  }

  /** Whether an army of this size sets out, goes on or comes home. There is no hurry: it grows until it is
    * overwhelming, or until it stops growing. An attack that failed was too small, so the next comes with more.
    */
  private def decideToMarch(size: Int, waitForRunners: Boolean): Unit = {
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
      !marching && !onlyByAir && size >= 20 && With.framesSince(marchedAt) > 24 * 120 && cutOff >= 8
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
      // An army that leaves after such a pause is too small to take a base
      else if (
        !marching && !(drop.isDefined && nextConquest.isEmpty) && !waitForRunners &&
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
