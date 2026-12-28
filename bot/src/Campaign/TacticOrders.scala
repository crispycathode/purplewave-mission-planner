package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import Micro.Actions.Action
import ProxyBwapi.Techs.Techs
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Tactics.Tactic
import bwapi.{Order => Doing, TechType, TilePosition, UnitType}
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** One standing order, from the list "orders" in plans/<mission>.json. Each covers every unit of the kinds it names,
  * now or later, and keeps them out of every squad. A unit belongs to the first order that names it. Places are tiles
  * unless said otherwise.
  *
  *   who       BWAPI unit type names. The only field that is required.
  *   start     frame from which the order holds. Until then its units belong to the army.
  *   end       frame from which it holds no more, and its units belong to the army.
  *   once      true: over for good when a unit within ten tiles of the end of the approach sees no more of the target
  *             there. Then the same units belong to the next order that names them, and begin it afresh.
  *
  * Gathering:
  *   muster    [[x,y]] one place to collect before setting out. Without it they set out at once.
  *   wave      how many must be at the muster before all of those there set out. Later units form the next wave.
  *   energy    how much each must have to count for the wave.
  *   tanks     so many Siege Tanks must be at the muster before a wave sets out.
  *   needs     how many nuclear missiles must be ready before a wave sets out.
  *   armed     true: they fight their way to the muster, too, instead of walking there under fire.
  *   spare     [count, frame]: from that frame on so many Marines near the first base are left to the bot's own
  *             defence, against raiders who would keep the workers from mining.
  *
  * On the route:
  *   route     [[x,y],...] places to pass, in order. Without a target, the units stay at the last one.
  *   spread    in tiles: on the route they fly in file this far apart, so that one EMP Shockwave takes the energy of
  *             one or two only. They do not wait for each other before the target, nor on the approach, where Lockdown
  *             stops one and he would stop all, and shoot down an enemy Science Vessel that comes near.
  *   abreast   so many beside each other in each rank of the file. One after another they are shot one after another.
  *   together  the first so many places of the route they pass side by side and fight whatever they meet; the file
  *             begins after that.
  *   patience  seconds they wait for each other at each of those first places. 20 without it, which is too few for a
  *             large army in a narrow way.
  *   company   BWAPI type of a unit of ours. They strike the target only once such a one has come within 12 tiles of
  *             the end of the route (or to "meet"), and until then clear that end of whatever is there.
  *   meet      [[x,y]] one of the places of the route. They go on from there only when the company, aboard or not, has
  *             come within 8 tiles of it.
  *   each      [[x,y],...] at the end of the route they fight until the Beacon there is gone, then each goes to another
  *             of these places, the first places first: XTerran07 has empty Goliaths, and each takes one Marine.
  *
  * Striking:
  *   target    BWAPI unit type of one enemy, the one nearest to where the way leads. At the end of the route they wait
  *             for each other (25 seconds at most), then strike it and nothing else, whatever shoots at them.
  *   approach  [[x,y],...] places to pass on the way from there to the target, the last one close enough to see it. Or
  *             a list of several such ways: the units take turns, so that they do not queue at one gap.
  *   reach     in pixels: on the approach, and until within reach of the target, they fight whatever comes this near,
  *             detectors on the ground too.
  *   run       true: on the approach they fight nobody, whatever "reach" says, for a target that falls within seconds
  *             once enough of them get there.
  *   snipe     true: on the approach they fight as "reach" says, but as soon as the target is in range they go no
  *             further and shoot nothing else.
  *   past      so many places of the approach they run by before they fight as "reach" says, such as a Bunker beside
  *             the way.
  *   guards    a share from 0 to 1 who, having come near, fight whatever is there instead of striking: with 0.25, every
  *             fourth unit.
  *   hold      seconds to stand at the end of the approach, until the target has lost a fifth of its health.
  *   spots     [[x,y],...] in pixels: where each stands to strike, the toughest unit first. Without it, wherever there
  *             is room.
  *   dig       [[x,y],...] tiles where Siege Tanks dig in after those first places, once they can, and shell the target
  *             from there and nothing else. The others go to the end of the approach and guard it. No wave sets out
  *             before Siege Mode is known.
  *   nuke      true, for Ghosts: once their muster is reached and a missile is ready, follow the strikers of the other
  *             orders in, and call it down beside the target.
  *
  * Other work:
  *   garrison  true: get into the nearest Bunker with room, else hold position. Ignores the other fields.
  *   work      true: these are workers who stay at the town hall nearest to them, mine there, fill a gas building, and
  *             repair damaged Bunkers and town halls if they can. They fight off ground units that come within 9 tiles
  *             of the town hall, if they are many enough. Ignores the other fields but "build".
  *   build     [[type, x, y, after],...] what these workers build, in order, as near to that tile as the game allows.
  *             "after" may be left out: a type we must have first. A supply building is not taken in turn but built
  *             whenever that race is within 9 of its supply limit.
  */
case class StandingOrder(
    kinds: Set[String],
    route: Vector[Tile],
    target: Option[UnitType],
    spots: Vector[Pixel],
    garrison: Boolean,
    wave: Int = 1,
    muster: Option[Tile] = None,
    work: Boolean = false,
    build: Vector[(UnitType, Tile, Option[UnitType])] = Vector.empty,
    approach: Vector[Vector[Tile]] = Vector.empty,
    guards: Double = 0.0,
    reach: Int = 0,
    needs: Int = 0,
    hold: Int = 0,
    nuke: Boolean = false,
    once: Boolean = false,
    energy: Int = 0,
    spread: Int = 0,
    together: Int = 0,
    abreast: Int = 1,
    company: Option[UnitType] = None,
    meet: Option[Tile] = None,
    start: Int = 0,
    patience: Int = 20,
    run: Boolean = false,
    armed: Boolean = false,
    snipe: Boolean = false,
    past: Int = 0,
    dig: Vector[Tile] = Vector.empty,
    tanks: Int = 0,
    spare: Int = 0,
    spareFrom: Int = 0,
    end: Int = Int.MaxValue,
    each: Vector[Tile] = Vector.empty
) {
  def takes(unit: FriendlyUnitInfo): Boolean = With.frame >= start && With.frame < end &&
    kinds.contains(unit.unitClass.bwapiType.toString) &&
    (spare == 0 || !StandingOrder.spared(this).contains(unit))
}

object StandingOrder {

  /** The Marines that "spare" leaves at home. */
  private val stay            = new mutable.HashSet[FriendlyUnitInfo]
  private var staySeen        = -1
  private lazy val home: Tile = With.geography.ourMain.townHallTile

  def spared(order: StandingOrder): collection.Set[FriendlyUnitInfo] = {
    if (staySeen != With.frame) {
      staySeen = With.frame
      if (With.frame < 24) stay.clear()
      stay --= stay.filterNot(_.alive).toVector
      if (With.frame >= order.spareFrom && stay.size < order.spare)
        stay ++= With.units.ours
          .filter(u =>
            u.complete && u.unitClass.bwapiType == UnitType.Terran_Marine && !stay.contains(u) &&
              u.tile.tileDistanceFast(home) < 20
          )
          .toVector
          .sortBy(_.id)
          .take(order.spare - stay.size)
    }
    stay
  }

  /** The building that some workers would start now if there were money. Production may hold back for it. */
  var wanted: Option[UnitType] = None

  /** Those who had to "meet" the company have gone on from that place, so the company may follow. */
  var struck   = false
  var struckAt = 0

  def read(plan: Option[Json]): Vector[StandingOrder] = plan
    .filter(_.has("orders"))
    .map(_.at("orders").asJsonList.asScala.map(one).toVector)
    .getOrElse(Vector.empty)

  private def one(json: Json): StandingOrder = {
    def number(key: String, otherwise: Int): Int =
      Option(json.at(key)).map(_.asInteger.intValue).getOrElse(otherwise)

    StandingOrder(
      kinds = json.at("who").asJsonList.asScala.map(_.asString).toSet,
      route = Goal.tiles(json.at("route")),
      target = Option(json.at("target")).map(name => UnitType.valueOf(name.asString)),
      spots = Option(json.at("spots"))
        .map(_.asJsonList.asScala.map(at => Pixel(at.at(0).asInteger, at.at(1).asInteger)).toVector)
        .getOrElse(Vector.empty),
      garrison = json.has("garrison"),
      wave = number("wave", 1),
      muster = Goal.tiles(json.at("muster")).headOption,
      work = json.has("work"),
      build = Option(json.at("build")).map(buildings).getOrElse(Vector.empty),
      approach = Option(json.at("approach"))
        .filter(_.asJsonList.size > 0)
        .map(ways =>
          if (ways.at(0).at(0).isArray) ways.asJsonList.asScala.map(Goal.tiles).toVector
          else Vector(Goal.tiles(ways))
        )
        .getOrElse(Vector.empty),
      guards = Option(json.at("guards")).map(_.asDouble.doubleValue).getOrElse(0.0),
      reach = number("reach", 0),
      needs = number("needs", 0),
      hold = number("hold", 0),
      nuke = json.has("nuke"),
      once = json.has("once"),
      energy = number("energy", 0),
      spread = number("spread", 0),
      together = number("together", 0),
      abreast = number("abreast", 1),
      company = Option(json.at("company")).map(name => UnitType.valueOf(name.asString)),
      meet = Goal.tiles(json.at("meet")).headOption,
      start = number("start", 0),
      patience = number("patience", 20),
      run = json.has("run"),
      armed = json.has("armed"),
      snipe = json.has("snipe"),
      past = number("past", 0),
      dig = Goal.tiles(json.at("dig")),
      tanks = number("tanks", 0),
      spare = Option(json.at("spare")).map(_.at(0).asInteger.intValue).getOrElse(0),
      spareFrom = Option(json.at("spare")).map(_.at(1).asInteger.intValue).getOrElse(0),
      end = number("end", Int.MaxValue),
      each = Goal.tiles(json.at("each"))
    )
  }

  /** The list "build", without what the limits forbid. */
  private def buildings(json: Json): Vector[(UnitType, Tile, Option[UnitType])] =
    json.asJsonList.asScala
      .map(item =>
        (
          UnitType.valueOf(item.at(0).asString),
          Tile(item.at(1).asInteger, item.at(2).asInteger),
          Option(item.asJsonList).filter(_.size > 3).map(list => UnitType.valueOf(list.get(3).asString))
        )
      )
      .filter { case (building, _, _) => Campaign.limits.build.allows(building) }
      .toVector
}

/** The place that the band of a mission without a base wants to be at, while nobody can walk there but a Nydus Canal of
  * ours may lead there.
  */
object Tunnel {
  var to: Option[Pixel] = None

  /** To the bot the tile under a building is no ground, so ask of the tiles around. */
  def near(a: Tile, b: Tile): Boolean = {
    def foot(t: Tile) = (for (x <- -3 to 4; y <- -3 to 4; n = t.add(x, y); if n.valid && n.walkable)
      yield n).sortBy(_.tileDistanceSquared(t)).headOption
    foot(a).exists(x => foot(b).exists(y => Campaign.sameGround(x, y)))
  }
}

/** Carries out the blackboard's standing orders. The units are kept out of squads by MissionPlanner.keepOut. */
class TacticOrders extends Tactic {

  /** How far along the route each unit has come. */
  private val routeStep = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** Who has set out from the muster. */
  private val setOut = new mutable.HashSet[FriendlyUnitInfo]

  /** Who is off to strike, from the end of the route. */
  private val strikers = new mutable.HashSet[FriendlyUnitInfo]

  /** The place in "spots" that each has taken. */
  private val spotOf = new mutable.HashMap[FriendlyUnitInfo, Pixel]
  private val health = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** How far along the approach each striker has come. */
  private val approachStep = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** Whether each striker is one of the "guards", and how many have been asked. */
  private val isGuard = new mutable.HashMap[FriendlyUnitInfo, Boolean]
  private var asked   = 0

  /** Which of several approaches each striker takes, and the last one given out. */
  private val laneOf   = new mutable.HashMap[FriendlyUnitInfo, Int]
  private var lastLane = -1

  /** The most who were ready at the muster, and since when. */
  private val crowd = new mutable.HashMap[StandingOrder, (Int, Int)]

  /** The turn of each who goes in file. */
  private val place = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** When somebody first stood at the end of the approach, and at the end of the route. */
  private val approached = new mutable.HashMap[StandingOrder, Int]
  private val firstThere = new mutable.HashMap[StandingOrder, Int]
  private val told       = new mutable.HashMap[StandingOrder, Int]

  /** Orders with "once" that are done. */
  private val over = new mutable.HashSet[StandingOrder]

  private def live: Seq[StandingOrder] =
    if (over.isEmpty) With.blackboard.orders() else With.blackboard.orders().filterNot(over.contains)

  /** An order with "once" is over when its target is gone; its units then begin the next one afresh. */
  private def finish(): Unit = live.filter(_.once).foreach(order => {
    val end = order.approach.headOption.flatMap(_.lastOption).orElse(order.route.lastOption).map(_.center)
    def seenThere(at: Pixel) =
      takers(order).exists(u => strikers.contains(u) && u.pixelDistanceCenter(at) < 32 * 10)
    def left(at: Pixel) = With.units.enemy.exists(enemy =>
      order.target.contains(enemy.unitClass.bwapiType) && enemy.alive &&
        enemy.pixelDistanceCenter(at) < 32 * 12
    )
    if (end.exists(at => seenThere(at) && !left(at))) {
      With.logger.debug(f"CAMPAIGN order: no more ${order.target.get} at ${end.get.tile}")
      takers(order).foreach(u => {
        routeStep -= u
        setOut -= u
        strikers -= u
        approachStep -= u
        spotOf -= u
        laneOf -= u
      })
      over += order
    }
  })

  /** The units of an order, the toughest first. */
  private def takers(order: StandingOrder): Vector[FriendlyUnitInfo] = With.units.ours
    .filter(unit =>
      unit.complete && !unit.loaded && live.find(_.takes(unit)).contains(order)
    )
    .toVector
    .sortBy(unit => (-unit.unitClass.maxTotalHealth, unit.id))

  /** Workers who wait for the place of the first base to be cleared stay behind: beside the army they would be killed.
    */
  private def held: Seq[FriendlyUnitInfo] = if (Campaign.active && Economy.holdWorkers)
    With.units.ours.filter(u => u.complete && u.unitClass.isWorker).toSeq
  else Seq.empty

  private object Hold extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (unit.bwapiUnit.getOrder != Doing.HoldPosition && With.frame % 12 == 0) unit.bwapiUnit.holdPosition()
  }

  /** Whoever stands under a nuclear missile that is being called down leaves until it has fallen. The launch takes some
    * fourteen seconds and the blast reaches eight tiles.
    */
  private val dots    = new mutable.HashMap[Pixel, Int]
  private val shelter = new mutable.HashMap[(FriendlyUnitInfo, Pixel), Option[Vector[Pixel]]]

  /** The nearest such place on foot, step by step round buildings and minerals: with the usual distances the Drones run
    * into dead ends, such as the corner between an Extractor and a cliff. A gap of one tile counts as six steps, for a
    * crowd of Drones jams in one, and the whole way is given, since the game would choose the gap again. No two get the
    * same place.
    */
  private def wayOut(from: Tile, goal: Tile => Boolean): Option[Vector[Pixel]] = {
    val shut = new mutable.HashSet[Tile]
    With.units.all.filter(b => b.unitClass.isBuilding && !b.flying && b.alive).foreach(b =>
      for (x <- 0 until b.unitClass.tileWidth; y <- 0 until b.unitClass.tileHeight)
        shut += b.tileTopLeft.add(x, y)
    )
    def open(t: Tile) = t.valid && t.walkable && !shut.contains(t)
    def wide(t: Tile) = (-1 to 1).forall(x => (-1 to 1).forall(y => open(t.add(x, y))))
    val taken         = shelter.values.flatten.flatMap(_.lastOption).map(_.tile).toSet
    val cost          = mutable.HashMap(from -> 0)
    val back          = new mutable.HashMap[Tile, Tile]
    val queue         = mutable.PriorityQueue((0, from))(Ordering.by((q: (Int, Tile)) => -q._1))
    while (queue.nonEmpty && cost.size < 4000) {
      val (c, t) = queue.dequeue()
      if (goal(t) && !taken.contains(t)) return Some(Iterator.iterate(Option(t))(
        _.flatMap(back.get)
      ).takeWhile(_.isDefined).flatten.map(_.center).toVector.reverse)
      if (c == cost(t)) Seq(t.add(1, 0), t.add(-1, 0), t.add(0, 1), t.add(0, -1)).filter(open).foreach(n => {
        val next = c + (if (wide(n)) 1 else 6)
        if (next < cost.getOrElse(n, Int.MaxValue)) {
          cost(n) = next
          back(n) = t
          queue.enqueue((next, n))
        }
      })
    }
    None
  }

  private def dodgers: Seq[(FriendlyUnitInfo, Vector[Pixel])] = if (!Campaign.active || With.self.isProtoss)
    Seq.empty
  else {
    With.game.getNukeDots.asScala.map(p => Pixel(p.x, p.y)).foreach(p => {
      if (!dots.contains(p)) With.logger.debug(f"CAMPAIGN nuclear strike called down at ${p.tile}")
      dots(p) = With.frame
    })
    // The dot goes out some seconds before the missile falls: with a shorter memory the Drones would come back just in
    // time for it
    dots --= dots.filter(d => With.framesSince(d._2) > 24 * 13).keys.toVector
    if (dots.isEmpty) { shelter.clear(); Seq.empty }
    else With.units.ours.filter(u => u.complete && !u.loaded && u.canMove && !u.unitClass.isBuilding).flatMap(
      u =>
        Maff.minBy(dots.keys.filter(_.pixelDistance(u.pixel) < 32 * 14))(_.pixelDistance(u.pixel)).flatMap(
          d =>
            shelter.getOrElseUpdate(
              (u, d), {
                def safe(t: Tile) = dots.keys.forall(_.pixelDistance(t.center) > 32 * 11)
                if (u.flying) Maff.minBy(for (
                  r <- 11 to 14; a <- 0 until 16;
                  t = d.add(
                    (r * 32 * Math.cos(a * Math.PI / 8)).toInt,
                    (r * 32 * Math.sin(a * Math.PI / 8)).toInt
                  ).tile;
                  if t.valid && safe(t)
                ) yield t.center)(u.pixelDistanceCenter).map(Vector(_))
                else wayOut(u.tile, safe)
              }
            ).map(p => (u, p))
        )
    ).toVector
  }

  private var tunnelFrame                                             = -1
  private var tunnelers: Vector[(FriendlyUnitInfo, FriendlyUnitInfo)] = Vector.empty
  private val mouths = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** Who goes into which Nydus Canal of ours, because its other end is on the ground of the place we want and he is
    * not.
    */
  private def tunnel: Vector[(FriendlyUnitInfo, FriendlyUnitInfo)] = {
    if (tunnelFrame != With.frame) {
      tunnelFrame = With.frame
      tunnelers = Tunnel.to.map(goal => {
        val canals = With.units.ours.filter(c =>
          c.complete && c.unitClass.bwapiType == UnitType.Zerg_Nydus_Canal && c.bwapiUnit.getNydusExit != null
        ).filter { c =>
          val e = c.bwapiUnit.getNydusExit.getTilePosition
          Tunnel.near(Tile(e.getX, e.getY), goal.tile)
        }.toVector
        if (canals.isEmpty) Vector.empty
        else With.units.ours.filter(u =>
          u.complete && !u.loaded && u.canMove && !u.flying && !u.unitClass.isBuilding && !Tunnel.near(
            u.tile,
            goal.tile
          )
        ).toVector
          .flatMap(u =>
            Maff.minBy(canals.filter(c => Tunnel.near(u.tile, c.tileTopLeft)))(_.pixelDistanceCenter(u)).map((
              u,
              _
            ))
          )
      }).getOrElse(Vector.empty)
    }
    tunnelers
  }

  /** They go in once two thirds are there, or after 30 seconds: one by one they would come out one by one. */
  private def goThrough(): Unit = tunnel.groupBy(_._2).foreach { case (canal, all) =>
    val there = all.count(_._1.pixelDistanceCenter(canal) < 32 * 8)
    if (there > 0 && !mouths.contains(canal)) {
      mouths(canal) = With.frame
      With.logger.debug(f"CAMPAIGN ${all.size} go through the Nydus Canal at ${canal.tile}")
    }
    val open = there * 3 >= all.size * 2 || mouths.get(canal).exists(With.framesSince(_) > 24 * 30)
    all.foreach(p =>
      p._1.intend(this).setCanFlee(false).setAction(if (open) new Enter(canal)
      else new Walk(canal.pixel, near = 32 * 4))
    )
  }

  private class Enter(canal: FriendlyUnitInfo) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit =
      if (With.frame % 12 == 0 && !u.bwapiUnit.getOrder.toString.contains("Nydus"))
        u.bwapiUnit.rightClick(canal.bwapiUnit)
  }

  override def units: Seq[FriendlyUnitInfo] =
    dodgers.map(_._1) ++ tunnel.map(_._1) ++ held ++ live.flatMap(takers)

  override def launch(): Unit = {
    finish()
    held.foreach(_.intend(this).setCanFight(false).setCanFlee(false).setAction(Hold))
    live.foreach(carryOut)
    goThrough()
    val fleeing = dodgers
    // Whoever calls the missile down: without him it does not come
    val callers = if (dots.isEmpty) Vector.empty
    else With.units.enemy.filter(e =>
      e.alive && e.unitClass.bwapiType.toString.contains("Ghost") &&
        dots.keys.exists(_.pixelDistance(e.pixel) < 32 * 14) && With.framesSince(e.lastSeen) < 240
    ).toVector
    if (fleeing.nonEmpty && With.frame % 48 == 0)
      With.logger.debug(f"CAMPAIGN out of the way: callers ${callers.map(c =>
          f"${c.tile} seen ${c.visible} detected ${c.detected}"
        )}, " + fleeing.groupBy(_._1.unitClass).map(g =>
        g._1 + " " + g._2.map(d => f"${d._1.tile}>${d._2.last.tile} in ${d._2.size}").mkString(" ")
      ).mkString("; "))
    val eyes = callers.filterNot(_.detected).flatMap(c =>
      fleeing.map(_._1).filter(_.unitClass.isDetector).sortBy(_.pixelDistanceCenter(c)).take(2).map((_, c))
    ).toMap
    fleeing.foreach(d => {
      val foe = Maff.minBy(callers.filter(c =>
        c.detected && !d._1.unitClass.isWorker && d._1.canAttack(c) && d._1.pixelDistanceEdge(c) < 32 * 14
      ))(_.pixelDistanceCenter(d._1))
      d._1.intend(this).setCanFight(false).setCanFlee(false).setAction(if (foe.isDefined) new Shoot(foe.get)
      else eyes.get(d._1).map(c => new Walk(c.pixel)).getOrElse(new Follow(d._2)))
    })
  }

  private def carryOut(order: StandingOrder): Unit = {
    val all = takers(order)
    // Of several, the one nearest to where the way leads
    val wayEnd = order.approach.headOption.flatMap(_.lastOption).orElse(order.route.lastOption)
    val target = order.target.flatMap(kind =>
      Maff.minBy(With.units.enemy.filter(enemy => enemy.unitClass.bwapiType == kind && enemy.alive))(enemy =>
        (wayEnd.map(_.center.pixelDistance(enemy.pixel)).getOrElse(0.0), enemy.id)
      )
    )
    if (order.work) work(order, all)
    else if (order.nuke) nuke(order, all, target)
    else if (order.garrison) all.foreach(_.intend(this).setAction(Garrison))
    else if (all.nonEmpty) {
      leaveMuster(order, all)
      followRoute(order, all)
      beginStrike(order, all)
      takeSpots(order)
      logProgress(order, all, target)
      sweep(order, all, target)
      all.filter(strikers.contains).foreach(logHurt)
      // In file: whoever is next waits until the one before has gone on far enough
      val waiting = all.filter(unit => setOut.contains(unit) && !strikers.contains(unit))
      val file    = if (order.spread > 0) waiting
        .filter(u => routeStep(u) < order.route.size && routeStep(u) >= order.together)
        .sortBy(u => (place.getOrElseUpdate(u, place.size), u.id))
      else Vector.empty
      val early = file
        .zip(file.drop(order.abreast))
        .filter(pair => pair._1.pixelDistanceCenter(pair._2) < 32 * order.spread)
        .map(_._2)
        .toSet
      all.foreach(unit =>
        unit.intend(this).setAction(nextAction(order, unit, target, early.contains(unit)))
      )
    }
  }

  ///////////////////////////
  // Marching and striking //
  ///////////////////////////

  private def leaveMuster(order: StandingOrder, all: Vector[FriendlyUnitInfo]): Unit = {
    val home = all.filterNot(setOut.contains)
    val fit  = home.count(u =>
      order.muster.exists(m => u.pixelDistanceCenter(m.center) < 32 * 8) && u.energy >= order.energy
    )
    if (fit > crowd.get(order).map(_._1).getOrElse(0) || fit == 0) crowd(order) = (fit, With.frame)
    def tanksReady = (order.dig.isEmpty || knowsSiege) &&
      home.count(u =>
        Bombard.isTank(u) && u.pixelDistanceCenter(order.muster.get.center) < 32 * 8
      ) >= order.tanks
    // When nobody has joined for two minutes, two thirds of a large wave go: money or supply has run out
    if (
      order.muster.isEmpty
      || tanksReady && missiles >= order.needs && aboard(order) &&
      (fit >= order.wave ||
        order.wave >= 6 && 3 * fit >= 2 * order.wave && With.framesSince(crowd(order)._2) > 24 * 120)
    ) {
      crowd -= order
      setOut ++= home
      joinedBy -= order
      if (order.meet.isDefined) StandingOrder.struck = false
      gate.keys.filter(_._1 == order).toVector.foreach(gate.remove)
      if (home.nonEmpty) {
        val kinds = home.map(_.unitClass.toString).distinct.mkString(", ")
        With.logger.debug(f"CAMPAIGN order: ${home.size} set out, $kinds")
      }
    }
  }

  private val joinedBy = new mutable.HashSet[StandingOrder]

  private def joined(order: StandingOrder): Boolean = joinedBy(order) || order.company.exists(kind =>
    order.meet.exists(m =>
      With.units.ours.exists(u => u.unitClass.bwapiType == kind && u.pixelDistanceCenter(m.center) < 32 * 8)
    )
  ) && {
    joinedBy += order
    true
  }

  /** Whether the company goes with them. Without the passenger aboard they would wait far from home and be worn down.
    */
  private def aboard(order: StandingOrder): Boolean = order.meet.isEmpty ||
    order.company.forall(kind => With.units.ours.exists(u => u.unitClass.bwapiType == kind && u.loaded))

  private def met(order: StandingOrder): Boolean = order.company.forall(kind =>
    order.route.lastOption.exists(end =>
      With.units.ours.exists(u =>
        u.unitClass.bwapiType == kind && u.transport.isEmpty && u.pixelDistanceCenter(end.center) < 32 * 12
      )
    )
  )

  /** Who has "reach" also defends the muster and what stands round it, such as the Drones beside it. */
  private def intruder(order: StandingOrder, unit: FriendlyUnitInfo): Option[UnitInfo] =
    if (order.reach == 0) None
    else
      Maff.minBy(With.units.enemy.filter(e =>
        e.visible && !e.invincible && !e.unitClass.isBuilding &&
          (if (e.flying) unit.canAttackAir else unit.canAttackGround) &&
          e.pixelDistanceCenter(order.muster.get.center) < 32 * 14
      ))(_.pixelDistanceEdge(unit))

  private def followRoute(order: StandingOrder, all: Vector[FriendlyUnitInfo]): Unit = {
    all.filter(setOut.contains).foreach(unit => {
      // A crowd cannot stand on one tile
      def nearEnough(step: Int): Int =
        if (order.meet.contains(order.route(step))) 32 * 7
        else if (step == order.route.size - 1 && order.wave > 1 || step < order.together) 32 * 4
        else 96

      var step = routeStep.getOrElse(unit, 0)
      while (
        step < order.route.size
        && unit.pixelDistanceCenter(order.route(step).center) < nearEnough(step)
        && (step >= order.together || gathered(unit, order, all))
        && (!order.meet.contains(order.route(step)) || joined(order))
      ) step += 1
      routeStep(unit) = step
    })
    // The company was lost on the way: home, and once more together, rather than be worn down out there
    if (order.meet.isDefined && !StandingOrder.struck && all.exists(setOut.contains) && !aboard(order)) {
      With.logger.debug("CAMPAIGN order: the company is lost, all go home")
      all.foreach(unit => {
        setOut -= unit
        routeStep -= unit
        strikers -= unit
      })
    }
  }

  private def beginStrike(order: StandingOrder, all: Vector[FriendlyUnitInfo]): Unit = {
    val waiting = all.filter(unit => setOut.contains(unit) && !strikers.contains(unit))
    val there   = waiting.filter(routeStep(_) >= order.route.size)
    if (there.nonEmpty) firstThere.getOrElseUpdate(order, With.frame)
    // Whoever is more than 25 seconds late follows alone
    if (
      order.target.isDefined
      && there.nonEmpty
      && (order.meet.isDefined || met(order))
      && (order.spread > 0 || there.size == waiting.size ||
        order.meet.isDefined && 4 * there.size >= 3 * waiting.size ||
        With.framesSince(firstThere(order)) > 24 * 25)
    ) {
      // The Overlords are half as fast and go first: the Overmind must not die before their passenger is set down
      if (order.meet.isDefined && !StandingOrder.struck) {
        StandingOrder.struck = true
        StandingOrder.struckAt = With.frame
      }
      if (order.meet.isEmpty || With.framesSince(StandingOrder.struckAt) >= 40) {
        strikers ++= (if (order.meet.isDefined) waiting else there)
        firstThere -= order
        With.logger.debug(f"CAMPAIGN order: ${there.map(_.unitClass).mkString(", ")} strike")
      }
    }
  }

  private def takeSpots(order: StandingOrder): Unit = strikers
    .filter(unit => order.takes(unit) && unit.alive && !spotOf.contains(unit))
    .toVector
    .sortBy(unit => (-unit.unitClass.maxTotalHealth, unit.id))
    .foreach(unit =>
      order.spots
        .find(spot => !spotOf.exists { case (owner, taken) => owner.alive && taken == spot })
        .foreach(spotOf(unit) = _)
    )

  private def nextAction(
      order: StandingOrder,
      unit: FriendlyUnitInfo,
      target: Option[UnitInfo],
      early: Boolean
  ): Action =
    if (!setOut.contains(unit))
      intruder(order, unit).map(new Fight(_)).getOrElse(
        if (order.armed && unit.pixelDistanceCenter(order.muster.get.center) > 32 * 5)
          new Storm(order.muster.get.center)
        else new Walk(order.muster.get.center, near = 32 * 5)
      )
    else if (strikers.contains(unit)) strike(order, unit, target)
    else if (scienceVessel(order, unit).isDefined) new Shoot(scienceVessel(order, unit).get)
    else if (routeStep(unit) < order.together)
      if (
        order.meet.contains(order.route(routeStep(unit))) &&
        unit.pixelDistanceCenter(order.route(routeStep(unit)).center) < 32 * 6
      ) new Walk(
        order.route(routeStep(unit)).center,
        near = 32 * 5
      ) // a quiet place only for who chases nobody
      else new Storm(order.route(routeStep(unit)).center)
    else if (early) new Walk(unit.pixel)
    else if (order.each.nonEmpty && routeStep(unit) >= order.route.size) goToBerth(order, unit)
    else if (order.company.isDefined && order.meet.isEmpty && routeStep(unit) >= order.route.size)
      new Storm(order.route.last.center)
    else new Walk(
      order.route.lift(Math.min(routeStep(unit), order.route.size - 1)).map(_.center).getOrElse(unit.pixel),
      near = if (routeStep(unit) >= order.route.size && order.wave > 1) 32 * 4 else 48
    )

  /** For units that fly in file: the nearest Science Vessel, to be shot. */
  private def scienceVessel(order: StandingOrder, unit: FriendlyUnitInfo): Option[UnitInfo] =
    if (order.spread == 0) None
    else Maff.minBy(With.units.enemy.filter(e =>
      e.visible && !e.invincible && e.unitClass.bwapiType == UnitType.Terran_Science_Vessel &&
        e.pixelDistanceCenter(unit) < 32 * 11
    ))(_.pixelDistanceCenter(unit))

  private def strike(order: StandingOrder, unit: FriendlyUnitInfo, target: Option[UnitInfo]): Action = {
    val way =
      if (order.approach.isEmpty) Vector.empty
      else order.approach(laneOf.getOrElseUpdate(
        unit, {
          lastLane += 1
          lastLane
        }
      ) % order.approach.size)
    var step = approachStep.getOrElse(unit, 0)
    while (step < way.size && unit.pixelDistanceCenter(way(step).center) < 96) step += 1
    approachStep(unit) = step

    val atTarget = target.exists(enemy => enemy.visible && unit.pixelDistanceEdge(enemy) < 24)
    if (order.run) stim(unit)
    val hits = order.snipe && target.exists(enemy =>
      enemy.visible && unit.pixelDistanceEdge(enemy) < (if (Bombard.isTank(unit)) 32 * 7 else 32 * 4) - 8
    )
    val foe =
      if (order.reach == 0 || order.run || order.company.isDefined || atTarget || step < order.past || hits)
        None
      else Maff.minBy(With.units.enemy.filter(enemy =>
        enemy.visible
          && !enemy.flying
          && !enemy.invincible
          && (enemy.canAttackGround
            || enemy.unitClass.isBuilding
            && enemy.unitClass.isDetector
            && !order.target.contains(enemy.unitClass.bwapiType))
          && !enemy.unitClass.isWorker
          && unit.pixelDistanceEdge(enemy) < order.reach
      ))(unit.pixelDistanceEdge(_))

    // Nearly dead, and the one who has to stand beside it when it dies is not there yet: hit what stands about
    // meanwhile
    if (
      order.company.isDefined && target.exists(t =>
        t.visible && t.hitPoints < 1000 && !With.units.ours.exists(c =>
          order.company.contains(c.unitClass.bwapiType) && !c.loaded && c.pixelDistanceEdge(t) < 64
        )
      )
    ) new Storm(target.get.pixel.add(0, 64))
    else if (Bombard.isTank(unit) && order.dig.nonEmpty && step >= order.past && knowsSiege)
      new Dig(target, order.dig(pits.getOrElseUpdate(unit, pits.size) % order.dig.size).center)
    else if (hits) new Strike(target, None)
    else if (foe.isDefined) new Fight(foe.get)
    else if (
      step < way.size && order.spread > 0 && unit.energy >= 150 &&
      target.exists(t => t.visible && unit.pixelDistanceEdge(t) < 32 * 10)
    ) new Strike(target, spotOf.get(unit))
    else if (step < way.size && scienceVessel(order, unit).isDefined)
      new Shoot(scienceVessel(order, unit).get)
    else if (
      step >= way.size
      && order.hold > 0
      && way.nonEmpty
      && !target.exists(enemy => enemy.hitPoints < enemy.unitClass.maxHitPoints * 0.8)
      && With.framesSince(approached.getOrElseUpdate(order, With.frame)) < 24 * order.hold
    ) new Walk(way.last.center, near = 32 * 3)
    else if (step < way.size) new Walk(way(step).center)
    else if (order.dig.nonEmpty) new Guard(way.last.center)
    else if (isGuard.getOrElseUpdate(unit, nextIsGuard(order.guards)))
      new Guard(target.map(_.pixel).getOrElse(unit.pixel))
    else new Strike(target, spotOf.get(unit))
  }

  /** Counts one more striker, and says whether the share of guards calls for one now. */
  private def nextIsGuard(share: Double): Boolean = {
    asked += 1
    Math.floor(asked * share) > Math.floor((asked - 1) * share)
  }

  private def logProgress(
      order: StandingOrder,
      all: Vector[FriendlyUnitInfo],
      target: Option[UnitInfo]
  ): Unit =
    if (
      order.target.isDefined
      && all.exists(setOut.contains)
      && With.framesSince(told.getOrElse(order, -1000)) > 60
    ) {
      told(order) = With.frame
      val who = all.map(unit =>
        f"${unit.unitClass} ${unit.pixel} ${unit.hitPoints}+${unit.shieldPoints}${if (unit.energy > 0) " energy " +
            unit.energy
          else ""} ${unit.order}"
      )
      val aim = target.map(enemy =>
        f" | target ${enemy.hitPoints} ${if (enemy.visible) "seen" else "unseen"}"
      )
      val near = With.units.enemy
        .filter(enemy => enemy.visible && enemy.pixelDistanceCenter(all.head) < 32 * 9)
        .groupBy(_.unitClass.toString)
        .map { case (name, enemies) => name + " " + enemies.size }
      With.logger.debug(
        "CAMPAIGN order: " + who.mkString("; ") + aim.getOrElse("") + " | near " + near.mkString(", ")
      )
    }

  /** When a striker has lost health: who did it, and what may have given it away. */
  private def logHurt(unit: FriendlyUnitInfo): Unit = {
    val now = unit.hitPoints + unit.shieldPoints
    if (health.get(unit).exists(_ - now >= 10)) {
      val attackers = With.units.enemy
        .filter(enemy =>
          enemy.visible && (
            enemy.bwapiUnit.getOrderTarget == unit.bwapiUnit
              || enemy.bwapiUnit.getTarget == unit.bwapiUnit
          )
        )
        .map(enemy => f"${enemy.unitClass} ${enemy.pixel}")
        .take(8)
      val detectors = With.units.enemy
        .filter(enemy =>
          enemy.unitClass.isDetector && enemy.visible && enemy.pixelDistanceCenter(unit) < 32 * 13
        )
        .map(enemy => f"${enemy.unitClass} ${enemy.pixelDistanceCenter(unit)}%.0f")
      val bullets = With.game.getBullets.toArray(Array.empty[bwapi.Bullet]).map(_.getType).distinct
      With.logger.debug(
        f"CAMPAIGN striker ${unit.id} ${unit.unitClass} hurt at ${unit.pixel}: ${health(unit)} to $now by " +
          attackers.mkString(", ") +
          " | detectors " + detectors.mkString(", ") +
          " bullets " + bullets.mkString(", ")
      )
    }
    health(unit) = now
  }

  /** Orders with "each" whose Beacon is gone, and who goes to which place. */
  private val pressed = new mutable.HashSet[StandingOrder]
  private val berth   = new mutable.HashMap[FriendlyUnitInfo, Tile]

  /** Each to a place of his own, once the Beacon at the end of the route is gone. */
  private def goToBerth(order: StandingOrder, unit: FriendlyUnitInfo): Action = {
    val beacon = order.route.last
    if (
      !pressed(order) && With.framesSince(firstThere.getOrElse(order, With.frame)) > 96 &&
      !With.units.all.exists(b =>
        b.unitClass.bwapiType.isBeacon && b.alive && b.visible &&
          b.pixelDistanceCenter(beacon.center) < 96
      )
    ) {
      pressed += order
      With.logger.debug(
        f"CAMPAIGN order: $beacon is done, ${takers(order).size} go to one each of ${order.each.mkString(" ")}"
      )
    }
    if (!pressed(order)) new Storm(beacon.center)
    else {
      if (!berth.contains(unit))
        order.each.find(tile => !berth.values.exists(_ == tile)).foreach(berth(unit) = _)
      new Walk(berth.get(unit).map(_.center).getOrElse(unit.pixel), near = 40)
    }
  }

  /** Nobody on a ledge sees the building he is to shell: a Comsat Station shows it. */
  private def sweep(order: StandingOrder, all: Vector[FriendlyUnitInfo], target: Option[UnitInfo]): Unit =
    if (order.dig.nonEmpty) target
      .filter(prey =>
        !prey.visible && With.framesSince(swept) > 200 && all.exists(unit =>
          strikers.contains(unit) && isDug(unit) && unit.pixelDistanceEdge(prey) < 32 * 12
        )
      )
      .foreach(prey =>
        With.units.ours
          .filter(u =>
            u.complete && u.unitClass.bwapiType == UnitType.Terran_Comsat_Station && u.energy >= 50
          )
          .toVector
          .sortBy(-_.energy)
          .headOption
          .foreach(station => {
            swept = With.frame
            val sent = station.bwapiUnit.useTech(TechType.Scanner_Sweep, prey.pixel.bwapi)
            With.logger.debug(f"CAMPAIGN order: sweep over ${prey.unitClass} at ${prey.tile}: $sent")
          })
      )

  private var swept = -1000

  /////////////
  // Workers //
  /////////////

  /** Who is building now, since when, and how many of the kind there were. */
  private case class Builder(worker: FriendlyUnitInfo, since: Int, count: Int)

  /** The mineral patch or gas building where each worker mines. */
  private val patch = new mutable.HashMap[FriendlyUnitInfo, UnitInfo]

  /** How many of its list each order has built. */
  private val built = new mutable.HashMap[StandingOrder, Int]

  /** When each unit last got a command. */
  private val commandedAt = new mutable.HashMap[FriendlyUnitInfo, Int]

  private var builder: Option[Builder]               = None
  private var site: Option[(UnitType, TilePosition)] = None

  private def work(order: StandingOrder, all: Vector[FriendlyUnitInfo]): Unit = {
    build(order, all)
    val halls   = With.units.ours.filter(unit => unit.unitClass.isTownHall && unit.complete).toVector
    val patches = With.units.neutral
      .filter(field =>
        field.unitClass.isMinerals
          && field.mineralsLeft > 0
          && halls.exists(_.pixelDistanceCenter(field) < 32 * 13)
      )
      .toVector
    val gas = With.units.ours
      .filter(unit => unit.unitClass.isGas && unit.complete && unit.gasLeft > 0)
      .toVector
    patch.keys.filterNot(all.contains).toVector.foreach(patch.remove)
    val mending  = menders(all)
    val fighting = fighters(all, halls)

    all
      .filterNot(unit => builder.exists(_.worker == unit) || unit.bwapiUnit.isConstructing)
      .foreach(unit => {
        val body = unit.bwapiUnit
        if (fighting.contains(unit)) {
          val foe = fighting(unit).bwapiUnit
          unit.intend(this).setAction(new Once(if (body.getOrderTarget != foe) body.attack(foe)))
        } else if (mending.contains(unit)) {
          val building = mending(unit).bwapiUnit
          unit.intend(this).setAction(new Once(if (!body.isRepairing) body.repair(building)))
        } else mine(unit, halls, patches, gas)
      })
  }

  /** The first three workers near each damaged Bunker or town hall, with the building they repair. */
  private def menders(all: Vector[FriendlyUnitInfo]): Map[FriendlyUnitInfo, FriendlyUnitInfo] = {
    val hurt = With.units.ours
      .filter(unit =>
        unit.complete
          && unit.unitClass.isBuilding
          && unit.unitClass.isTerran
          && unit.hitPoints < unit.unitClass.maxHitPoints * 0.8
          && (unit.unitClass.isTownHall || unit.unitClass.bwapiType == UnitType.Terran_Bunker)
      )
      .toVector
    hurt.flatMap(building =>
      all
        .filter(_.pixelDistanceCenter(building) < 32 * 30)
        .sortBy(_.pixelDistanceCenter(building))
        .take(3)
        .map(worker => (worker, building))
    ).toMap
  }

  /** Four workers against each enemy who comes to kill them, unless together the enemies are too strong. */
  private def fighters(
      all: Vector[FriendlyUnitInfo],
      halls: Vector[FriendlyUnitInfo]
  ): mutable.Map[FriendlyUnitInfo, UnitInfo] = {
    val foes = With.units.enemy
      .filter(enemy =>
        enemy.visible
          && !enemy.flying
          && !enemy.unitClass.isBuilding
          && !enemy.cloaked
          && enemy.canAttackGround
          && halls.exists(_.pixelDistanceCenter(enemy) < 32 * 9)
      )
      .toVector
    val fighting = new mutable.HashMap[FriendlyUnitInfo, UnitInfo]
    if (foes.map(_.totalHealth).sum < all.size * 20) foes.foreach(foe =>
      all
        .filterNot(unit =>
          fighting.contains(unit) || unit.hitPoints < 20 || unit.bwapiUnit.isConstructing
        )
        .sortBy(_.pixelDistanceCenter(foe))
        .take(4)
        .foreach(fighting(_) = foe)
    )
    fighting
  }

  /** Three workers for each gas building, and the rest spread over the mineral patches near their town hall. */
  private def mine(
      unit: FriendlyUnitInfo,
      halls: Vector[FriendlyUnitInfo],
      patches: Vector[UnitInfo],
      gas: Vector[FriendlyUnitInfo]
  ): Unit = {
    val body = unit.bwapiUnit
    val hall = Maff.minBy(halls)(_.pixelDistanceCenter(unit))
    if (patch.get(unit).exists(mined => !gas.contains(mined) && !patches.contains(mined))) patch.remove(unit)
    gas
      .find(building =>
        hall.exists(_.pixelDistanceCenter(building) < 32 * 13)
          && patch.values.count(_ == building) < 3
          && !patch.get(unit).exists(gas.contains)
      )
      .foreach(patch(unit) = _)
    if (!patch.contains(unit)) hall.foreach(home =>
      Maff.minBy(patches.filter(_.pixelDistanceCenter(home) < 32 * 13))(field =>
        160 * patch.values.count(_ == field) + field.pixelDistanceCenter(home)
      ).foreach(patch(unit) = _)
    )

    def carrying = body.isCarryingMinerals || body.isCarryingGas
    def mining   = body.isGatheringMinerals || body.isGatheringGas
    patch.get(unit).foreach(mined =>
      unit.intend(this).setAction(new Once(
        if (
          body.isIdle
          || (!mining && !carrying)
          || gas.contains(mined) && body.isGatheringMinerals && !body.isCarryingMinerals
        ) {
          if (carrying) body.returnCargo()
          else body.gather(mined.bwapiUnit)
        }
      ))
    )
  }

  /** The list "build": one building at a time, by one worker. */
  private def build(order: StandingOrder, all: Vector[FriendlyUnitInfo]): Unit = {
    // A Supply Depot, a Pylon or an Overlord
    def supplies(kind: UnitType): Boolean = kind.supplyProvided >= 16 && !kind.isResourceDepot
    def exists(kind: UnitType): Boolean   = With.units.ours.exists(_.unitClass.bwapiType == kind)

    val self   = With.game.self
    val next   = built.getOrElse(order, 0)
    val supply = order.build.find { case (kind, _, _) =>
      supplies(kind) &&
      self.supplyTotal(kind.getRace) < 400 &&
      self.supplyTotal(kind.getRace) - self.supplyUsed(kind.getRace) <= 18 &&
      !With.units.ours.exists(unit => unit.unitClass.bwapiType == kind && !unit.complete)
    }
    val now = supply.orElse(order.build.filterNot { case (kind, _, _) => supplies(kind) }.lift(next))

    StandingOrder.wanted = now
      .filter { case (_, _, after) => builder.isEmpty && after.forall(exists) }
      .map(_._1)
      .filter(kind =>
        kind.requiredUnits.keySet.toArray(Array.empty[UnitType]).forall(required =>
          With.units.ours.exists(unit => unit.complete && unit.unitClass.bwapiType == required)
        )
      )

    now.foreach { case (kind, near, after) =>
      def count = With.units.ours.count(_.unitClass.bwapiType == kind)

      if (builder.exists(count > _.count)) {
        if (!supplies(kind)) built(order) = next + 1
        builder = None
        With.logger.debug(f"CAMPAIGN order: started $kind")
      } else if (builder.exists(who => !who.worker.alive || With.framesSince(who.since) > 24 * 15))
        builder = None
      else if (
        builder.isEmpty
        && after.forall(exists)
        && With.self.minerals >= kind.mineralPrice
        && With.self.gas >= kind.gasPrice
        && With.game.canMake(kind)
      )
        Maff.minBy(all.filter(unit =>
          unit.pixelDistanceCenter(near.center) < 32 * 30 && !unit.bwapiUnit.isConstructing
        ))(_.pixelDistanceCenter(near.center)).foreach(worker => {
          val place = choosePlace(kind, near, worker)
          builder = Some(Builder(worker, With.frame, count))
          site = place.map((kind, _))
          if (site.isEmpty) With.logger.debug(f"CAMPAIGN order: no place for $kind")
        })
    }

    // Said again until the worker is on its way
    for (who <- builder; (kind, place) <- site if who.worker.alive && !who.worker.bwapiUnit.isConstructing) {
      val body = who.worker.bwapiUnit
      who.worker.intend(this).setAction(new Once(if (!body.isConstructing) {
        val accepted = body.build(kind, place)
        if (!accepted)
          With.logger.debug(
            f"CAMPAIGN order: cannot build $kind at $place: ${whyRefused(body, kind, place)}"
          )
      }))
    }
  }

  private def choosePlace(kind: UnitType, near: Tile, worker: FriendlyUnitInfo): Option[TilePosition] = {
    val guess = if (kind.isRefinery) near.bwapi else With.game.getBuildLocation(kind, near.bwapi, 16)
    if (kind.isRefinery || guess != null && With.game.canBuildHere(guess, kind, worker.bwapiUnit, true))
      Option(guess)
    else nearestLegal(kind, near, worker)
  }

  /** The game's own search for a place also offers ground we have never seen, where the order to build is refused every
    * time. So take the nearest place where the order would be accepted from this worker now, off the mining ground.
    */
  private def nearestLegal(kind: UnitType, near: Tile, worker: FriendlyUnitInfo): Option[TilePosition] = {
    val width  = kind.tileWidth
    val height = kind.tileHeight

    def mining(tile: Tile): Boolean =
      tile.base.exists(base => base.townHallArea.contains(tile) || base.resourcePathTiles.contains(tile))

    (for (
      ring <- 0 to 16;
      x    <- -ring to ring;
      y    <- -ring to ring if Math.max(Math.abs(x), Math.abs(y)) == ring
    ) yield near.add(x, y)).view
      .filter(tile => tile.valid && tile.add(width, height).valid)
      .filter(tile => With.game.canBuildHere(tile.bwapi, kind, worker.bwapiUnit, true))
      .find(tile => !new TileRectangle(tile, width, height).tiles.exists(mining))
      .map(_.bwapi)
  }

  /** Which of the checks behind a refused order to build failed, in the order the game's interface makes them. */
  private def whyRefused(body: bwapi.Unit, kind: UnitType, at: TilePosition): String = Vector(
    (!body.canCommand, "the worker takes no orders"),
    (!body.canBuild(false), f"the worker is busy (${body.getOrder})"),
    (!With.game.self.isUnitAvailable(kind), "the mission forbids it"),
    (With.self.minerals < kind.mineralPrice, f"minerals ${With.self.minerals}"),
    (With.self.gas < kind.gasPrice, f"gas ${With.self.gas}"),
    (!With.game.canMake(kind, body), "cannot be made (something it needs is missing)"),
    (!With.game.canBuildHere(at, kind, body, false), "the place is not free"),
    (!With.game.canBuildHere(at, kind, body, true), "the place has not been seen")
  ).filter(_._1).map(_._2).headOption.getOrElse("no check failed")

  /** One command, not repeated for a while. */
  private class Once(command: => Unit) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (With.framesSince(commandedAt.getOrElse(unit, -1000)) > 16) {
        commandedAt(unit) = With.frame
        command
      }
  }

  //////////////////////
  // Nuclear missiles //
  //////////////////////

  private def missiles: Int = With.units.ours.count(unit =>
    unit.unitClass.bwapiType == UnitType.Terran_Nuclear_Silo && unit.bwapiUnit.hasNuke
  )

  /** When a missile was last called down. */
  private var called = -10000

  private def nuke(order: StandingOrder, all: Vector[FriendlyUnitInfo], target: Option[UnitInfo]): Unit = {
    val friends = strikers.filter(_.alive).toVector
    val goal    = target.map(_.pixel).orElse(order.route.lastOption.map(_.center))
    all.foreach(ghost => ghost.intend(this).setAction(nukeAction(order, ghost, friends, goal, target)))
    if (With.framesSince(told.getOrElse(order, -1000)) > 60 && (friends.nonEmpty || called > 0)) {
      told(order) = With.frame
      val who = all.map(unit =>
        f"${unit.unitClass} ${unit.tile} ${unit.hitPoints} ${unit.order} " +
          f"${if (unit.cloaked) "cloaked" else ""} ${unit.energy}"
      )
      With.logger.debug(
        f"CAMPAIGN order: missiles $missiles, " + who.mkString("; ") +
          target.map(enemy => f" | target ${enemy.hitPoints}").getOrElse("")
      )
    }
  }

  private def nukeAction(
      order: StandingOrder,
      ghost: FriendlyUnitInfo,
      friends: Vector[FriendlyUnitInfo],
      goal: Option[Pixel],
      target: Option[UnitInfo]
  ): Action = {
    val body    = ghost.bwapiUnit
    val calling = body.getOrder.toString.startsWith("Nuke")
    val muster  = order.muster.map(_.center).getOrElse(ghost.pixel)
    // Five friends stand between him and the enemy
    val safe = goal.exists(pixel =>
      friends.count(_.pixelDistanceCenter(pixel) < ghost.pixelDistanceCenter(pixel) - 32) >= 5
    )
    val foes = With.units.enemy.exists(enemy =>
      enemy.visible && enemy.canAttackGround && enemy.pixelDistanceCenter(ghost) < 32 * 14
    )
    if (
      foes
      && !ghost.cloaked
      && ghost.energy > 30
      && With.self.hasTech(Techs.get(TechType.Personnel_Cloaking))
    ) new Once(body.cloak())
    else if (calling) new Once(())
    else if (safe && missiles > 0 && goal.isDefined) {
      // The missile does full damage four tiles around: aim three tiles short of its edge
      val aim = goal.get.project(ghost.pixel, 32 * 5)
      if (target.exists(_.pixelDistanceCenter(ghost) < 32 * 17) && With.framesSince(called) > 24 * 20)
        new Once({
          called = With.frame
          val accepted = body.useTech(TechType.Nuclear_Strike, aim.bwapi)
          With.logger.debug(
            f"CAMPAIGN order: nuclear strike from ${ghost.tile} at ${aim.tile}: accepted $accepted"
          )
        })
      else if (With.framesSince(called) > 24 * 20)
        new Walk(friends.minBy(_.pixelDistanceCenter(ghost)).pixel, near = 32 * 2)
      else new Walk(ghost.pixel)
    } else new Walk(
      if (friends.size >= 5 && missiles > 0) friends.minBy(_.pixelDistanceCenter(ghost)).pixel
      else muster,
      near = 32 * 4
    )
  }

  /////////////
  // Actions //
  /////////////

  private def go(unit: FriendlyUnitInfo, to: Pixel): Unit = {
    val body = unit.bwapiUnit
    if (
      body.getOrder != Doing.Move
      || body.getTargetPosition.getDistance(to.bwapi) > 8
      || body.isStuck
    ) body.move(to.bwapi)
  }

  private class Walk(to: Pixel, near: Int = 48) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (unit.pixelDistanceCenter(to) > near) {
        if (!rooted(unit)) go(unit, to)
      } else if (unit.bwapiUnit.getOrder != Doing.HoldPosition) unit.bwapiUnit.holdPosition()
  }

  /** Along a way, four tiles at a time. */
  private class Follow(way: Vector[Pixel]) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = {
      val to   = way(Math.min(way.size - 1, way.indices.minBy(i => u.pixelDistanceCenter(way(i))) + 4))
      val body = u.bwapiUnit
      // Not a new order every frame: Drones who mined lie on top of each other, and do not get apart when told anew all
      // the time
      if (u.pixelDistanceCenter(way.last) > 24) {
        if (
          With.framesSince(commandedAt.getOrElse(
            u,
            -1000
          )) > 20 && (body.getOrder != Doing.Move || body.isStuck ||
            body.getTargetPosition.getDistance(to.bwapi) > 48)
        ) { commandedAt(u) = With.frame; body.move(to.bwapi) }
      } else if (u.bwapiUnit.getOrder != Doing.HoldPosition) u.bwapiUnit.holdPosition()
    }
  }

  /** Stand exactly there: a step to the side may be in sight of a detector. */
  private class Strike(target: Option[UnitInfo], spot: Option[Pixel]) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit = {
      val body = unit.bwapiUnit
      if (
        spot.exists(_.pixelDistance(unit.pixel) > 6)
        && !target.exists(enemy =>
          unit.pixelDistanceCenter(spot.get) < 48 && body.isInWeaponRange(enemy.bwapiUnit)
        )
      ) go(unit, spot.get)
      // Battlecruisers begin with the Yamato Gun, from farther than most defenders reach
      else if (body.getOrder.toString.contains("Yamato")) {}
      else if (
        unit.unitClass.bwapiType == UnitType.Terran_Battlecruiser && target.exists(_.visible) &&
        With.game.self.hasResearched(TechType.Yamato_Gun) && body.getEnergy >= 150
      ) {
        if (With.framesSince(commandedAt.getOrElse(unit, -1000)) > 24) {
          commandedAt(unit) = With.frame
          val sent = body.useTech(TechType.Yamato_Gun, target.get.bwapiUnit)
          With.logger.debug(f"CAMPAIGN Yamato by ${unit.id} at ${unit.tile}, energy ${body.getEnergy}: " +
            (if (sent) "sent"
             else
               f"refused, order ${body.getOrder}, can ${body.canUseTech(TechType.Yamato_Gun)}, there ${body.canTargetUnit(target.get.bwapiUnit)}"))
          if (!sent) body.attack(target.get.bwapiUnit)
        }
      } else target.foreach(enemy =>
        if (!enemy.visible) go(unit, enemy.pixel)
        else if (body.getOrderTarget != enemy.bwapiUnit || body.isIdle) body.attack(enemy.bwapiUnit)
      )
    }
  }

  /** Nobody waits for one under Lockdown, nor longer than twenty seconds after the first came near. */
  private val gate = new mutable.HashMap[(StandingOrder, Int), Int]

  private def gathered(
      unit: FriendlyUnitInfo,
      order: StandingOrder,
      all: Vector[FriendlyUnitInfo]
  ): Boolean = {
    val step = routeStep.getOrElse(unit, 0)
    With.framesSince(gate.getOrElseUpdate((order, step), With.frame)) > 24 * order.patience || !all.exists(
      v =>
        setOut.contains(v) && !v.bwapiUnit.isLockedDown && !strikers.contains(v) &&
          routeStep.getOrElse(v, 0) <= step && v.pixelDistanceCenter(order.route(step).center) > 32 * 7
    )
  }

  private def knowsSiege: Boolean = With.game.self.hasResearched(TechType.Tank_Siege_Mode)

  private def isDug(unit: FriendlyUnitInfo): Boolean =
    unit.unitClass.bwapiType == UnitType.Terran_Siege_Tank_Siege_Mode

  /** A Tank that is dug in goes nowhere, so one that should walk is raised first. */
  private def rooted(unit: FriendlyUnitInfo): Boolean = isDug(unit) && {
    if (With.frame % 24 == 0) unit.bwapiUnit.unsiege()
    true
  }

  /** The place in "dig" of each Tank. */
  private val pits = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** Goes to its place, digs in there and shells the target. */
  private class Dig(target: Option[UnitInfo], pit: Pixel) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (With.framesSince(commandedAt.getOrElse(unit, -1000)) > 8) {
        val body = unit.bwapiUnit
        // Within range of the target it digs in short of its place when it cannot or should not go on
        def nearEnough = target.exists(unit.pixelDistanceEdge(_) < 32 * 11.4) &&
          (unit.pixelDistanceCenter(pit) < 96 || body.isStuck || With.units.enemy.exists(enemy =>
            enemy.visible && enemy.canAttackGround && !enemy.unitClass.isWorker &&
              enemy.pixelDistanceEdge(unit) < 32 * 5
          ))
        if (body.getOrder == Doing.Sieging || body.getOrder == Doing.Unsieging) {}
        else if (!isDug(unit) && unit.pixelDistanceCenter(pit) > 40 && !nearEnough) {
          commandedAt(unit) = With.frame
          go(unit, pit)
        } else if (!isDug(unit)) {
          commandedAt(unit) = With.frame
          body.siege()
        } else target.filter(prey => prey.visible && body.getOrderTarget != prey.bwapiUnit).foreach(prey => {
          commandedAt(unit) = With.frame
          body.attack(prey.bwapiUnit)
        })
      }
  }

  private class Storm(to: Pixel) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (
        !rooted(unit) && (unit.bwapiUnit.isIdle ||
          With.framesSince(commandedAt.getOrElse(unit, -1000)) > 72 && !unit.bwapiUnit.isAttackFrame)
      ) {
        commandedAt(unit) = With.frame
        unit.bwapiUnit.attack(to.bwapi)
      }
  }

  /** Stim Packs when an enemy is near, for those with the health for it: without Medics it is not given back. */
  private def stim(unit: FriendlyUnitInfo): Unit =
    if (
      (unit.unitClass.bwapiType == UnitType.Terran_Marine ||
        unit.unitClass.bwapiType == UnitType.Terran_Firebat) &&
      With.frame % 8 == 0 && unit.hitPoints > 35 && !unit.bwapiUnit.isStimmed &&
      With.game.self.hasResearched(TechType.Stim_Packs) && With.units.enemy.exists(enemy =>
        enemy.visible && enemy.canAttackGround && !enemy.unitClass.isWorker &&
          enemy.pixelDistanceEdge(unit) < 32 * 6
      )
    ) unit.bwapiUnit.useTech(TechType.Stim_Packs)

  private class Shoot(foe: UnitInfo) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (unit.bwapiUnit.getOrderTarget != foe.bwapiUnit || unit.bwapiUnit.isIdle)
        unit.bwapiUnit.attack(foe.bwapiUnit)
  }

  /** Attack this enemy, or go on with the one at hand. */
  private class Fight(foe: UnitInfo) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit = {
      val body = unit.bwapiUnit
      stim(unit)
      // Stay with one until it is dead or gone: changing over wastes the blow
      val now = Option(body.getOrderTarget).filter(enemy =>
        enemy.exists
          && enemy.getPlayer.isEnemy(With.game.self)
          && !enemy.getType.isWorker
          && (enemy.getType.canAttack || enemy.getType.isBuilding)
          && !enemy.isFlying
          && body.getDistance(enemy) < 48
      )
      if (now.isEmpty && With.framesSince(commandedAt.getOrElse(unit, -1000)) > 8) {
        commandedAt(unit) = With.frame
        body.attack(foe.bwapiUnit)
      }
    }
  }

  /** Fight whoever is near this place. */
  private class Guard(around: Pixel) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit = {
      val body = unit.bwapiUnit
      // Those who shoot and move are a danger; what stands still is not worth the time unless it shoots at us too
      val foe = Maff.minBy(With.units.enemy.filter(enemy =>
        enemy.visible
          && !enemy.flying
          && !enemy.invincible
          && enemy.canAttackGround
          && !enemy.unitClass.isWorker
          && enemy.pixelDistanceCenter(unit) < 32 * 8
      ))(_.pixelDistanceEdge(unit))
      if (foe.isDefined) {
        if (
          body.getOrderTarget != foe.get.bwapiUnit
          && (!body.isAttackFrame)
          && With.framesSince(commandedAt.getOrElse(unit, -1000)) > 12
        ) {
          commandedAt(unit) = With.frame
          body.attack(foe.get.bwapiUnit)
        }
      } else if (unit.pixelDistanceCenter(around) > 32 * 5) go(unit, around)
      else if (body.isIdle) body.attack(around.bwapi)
    }
  }

  /** Get into the nearest Bunker with room, else hold position. */
  private object Garrison extends Action {
    private val sentAt = new mutable.HashMap[FriendlyUnitInfo, Int]

    override protected def perform(unit: FriendlyUnitInfo): Unit = {
      val body = unit.bwapiUnit
      val room = With.units.ours
        .filter(bunker =>
          bunker.complete
            && bunker.unitClass.bwapiType == UnitType.Terran_Bunker
            && bunker.bwapiUnit.getLoadedUnits.size < 4
            && bunker.pixelDistanceCenter(unit) < 32 * 40
        )
        .toVector
      if (room.isEmpty) { if (body.getOrder != Doing.HoldPosition) body.holdPosition() }
      else if (With.framesSince(sentAt.getOrElse(unit, -1000)) > 48) {
        sentAt(unit) = With.frame
        body.rightClick(Maff.minBy(room)(_.pixelDistanceCenter(unit)).get.bwapiUnit)
      }
    }
  }
}
