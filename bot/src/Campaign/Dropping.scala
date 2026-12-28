package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import ProxyBwapi.Races.{Protoss, Zerg}
import ProxyBwapi.UnitClasses.UnitClasses
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Utilities.UnitFilters.{IsBuilding, IsWarrior}
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** One entry of "drop" in a plan file (one object, or a list of them to do in turn).
  *
  * A Shuttle full of "units" flies straight to "target" and sets them down in "zone" [left, top, right, bottom], and
  * does not wait for an army. Further keys:
  *
  *   decoys   so many other Shuttles, full of guards
  *   vanguard flyers of these kinds fly ahead of all
  *   gather   there all wait for each other, then go on together
  *   route    the way, if not the one AirRoute finds
  *   speed    first wait for the faster engines
  *   count    how many of the first kind to have before leaving
  *   most     how many of them, if not a full Shuttle
  *   then     more targets, once nothing stands at the one before
  *   after    first build up like anywhere else, with "conquer" on this side of the water, until the army is so large.
  *            Without a base it is how many fighters wait at the start of the way before they go
  *   wait     on a "ferry", so many seconds are given to whoever can walk there to come to the start of the route
  *   fakes    so many false Shuttles fly along, made by High Templar who wait at home until they have the energy
  *   rush     whoever is set down strikes the target and nothing else
  *   beside   with "rush", one of "units" must stand beside the target when it falls: the others spare its last 600
  *            health until then
  *   spare    those of "units" beyond so many stay at home for a later drop
  *   reserve  kinds that stay at home this time
  *   ferry    nothing but a lift to the zone from where the route starts; the next drop follows as soon as all are
  *            over, or at once if fewer than "after" wait to be fetched
  *   beach    the zone is a quiet place away from the targets. Load after load lands there and holds it, and once so
  *            many are ashore they go for the targets on foot like any army; those of "units" follow its front and
  *            strike the target themselves when it gets there
  *
  * With "beach":
  *
  *   full     every load is as large as the first, not only as large as there are people for
  *   hunt     once ashore they go for the nearest enemy of this BWAPI type instead of the targets, until none is left
  *   screen   so many more Overlords fly empty ahead of the others, to be shot at first
  *   again    so many "decoys" for every load after the first, which follows it soon and finishes what is hurt
  *
  * With "beach" and a "siege" in the plan the first load waits for the Guardians, who leave with it and guard the beach
  * until the next load comes. They march only once the Guardians have come to them, and go where these are; "beside"
  * holds there too, below 1,500 health. With "beside" a load that waits long for its last Shuttles leaves with two
  * fewer every fifty seconds.
  */
case class Drop(json: Json) {
  private def number(key: String, otherwise: Int): Int =
    Option(json.at(key)).map(_.asInteger.intValue).getOrElse(otherwise)

  private def kindsOf(key: String): Set[String] =
    Option(json.at(key)).map(_.asJsonList.asScala.map(_.asString).toSet).getOrElse(Set.empty)

  private def place(key: String): Option[Tile] =
    Option(json.at(key)).flatMap(t => Goal.tiles(Json.array(t)).headOption)

  val kinds: Set[String]     = kindsOf("units")
  val vanguard: Set[String]  = kindsOf("vanguard")
  val landing: TileRectangle = {
    val z = json.at("zone").asJsonList.asScala.map(_.asInteger.intValue)
    TileRectangle(Tile(z(0), z(1)), Tile(z(2), z(3)))
  }

  val targets: Vector[Tile] = place("target").toVector ++ Goal.tiles(json.at("then"))
  val decoys: Int           = number("decoys", 0)
  val count: Int            = number("count", 0)
  val most: Int             = number("most", 8)
  val after: Int            = number("after", 0)
  val again: Int            = number("again", number("decoys", 0))
  val fakes: Int            = number("fakes", 0)
  val reserve: Set[String]  = kindsOf("reserve")
  val spare: Int            = number("spare", 1000)
  val ferry: Boolean        = json.has("ferry")
  val beach: Int            = number("beach", if (ferry) 1000 else 0)
  val waits: Int            = number("wait", 0)
  val gather: Option[Tile]  = place("gather")
  val speed: Boolean        = json.has("speed")

  /** The route, a point for each tile. */
  val way: Vector[Pixel] = {
    val at = Goal.tiles(json.at("route")).map(_.center)
    at.zip(at.drop(1)).flatMap { case (a, b) =>
      val n = Math.max(1, (a.pixelDistance(b) / 32).toInt)
      (0 until n).map(i => a.project(b, a.pixelDistance(b) * i / n))
    } ++ at.lastOption
  }

  /** Workers do not fight: they are set down, and the others are there to draw fire. */
  val rush: Boolean                = json.has("rush")
  val beside: Boolean              = json.has("beside")
  val screen: Int                  = number("screen", 0)
  val full: Boolean                = json.has("full")
  val hunt: Option[bwapi.UnitType] = Option(json.at("hunt")).map(t => bwapi.UnitType.valueOf(t.asString))
  val worker: Boolean              = kinds.forall(_.endsWith("Probe"))
  def takes(u: FriendlyUnitInfo): Boolean = kinds.contains(u.unitClass.bwapiType.toString)
  def leads(u: FriendlyUnitInfo): Boolean = vanguard.contains(u.unitClass.bwapiType.toString)
}
object Drop {
  def read(plan: Option[Json]): Vector[Drop] = plan.flatMap(p => Option(p.at("drop"))).map(d =>
    if (d.isArray) d.asJsonList.asScala.map(Drop(_)).toVector else Vector(Drop(d))
  ).getOrElse(Vector.empty)
}

/** Prepares each drop at home, sends it off by the blackboard's airlift, and tries again when it fails. */
trait Dropping extends CampaignGameplan {
  protected def drops: Vector[Drop]
  private var index    = 0
  private var trip     = 0
  private var wantedAt = -1
  private var tripAt   = 0
  private var quietAt  = 0

  /** Until all is ready, those who will fly fight at home like anybody else: whoever sits in a Shuttle defends nothing.
    */
  private var ready                              = false
  private var closest                            = Double.MaxValue
  private var closerAt                           = 0
  private var chase: Vector[Tile]                = Vector.empty
  private var strikers: Vector[FriendlyUnitInfo] = Vector.empty
  private var droppers: Vector[FriendlyUnitInfo] = Vector.empty
  private var fetchers: Set[FriendlyUnitInfo]    = Set.empty
  private var path: Vector[Pixel]                = Vector.empty
  private val emptyAt                            = new mutable.HashMap[Tile, Int]
  private val felled                             = new mutable.HashSet[Tile]

  /** What to build and train at home meanwhile. */
  protected def homework(): Unit = gatewayArmy(4)

  /** With "beach": those who wait for a Shuttle or strike a target. The others ashore are the army. */
  private var kept: Set[FriendlyUnitInfo]                  = Set.empty
  private var inland                                       = false
  private var joined                                       = false
  private var quarry: Option[ProxyBwapi.UnitInfo.UnitInfo] = None

  private val reserve = 1500
  private val toldAt  = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** "beach" with "beside": who must stand by the target walks in the middle of the army until ten of it are there, and
    * then goes in. The sixteen nearest shoot at the target and nothing else, down to the health it keeps until he
    * stands there: left to themselves they would shoot at everything but the target.
    */
  private def finish(
      d: Drop,
      at: Tile,
      target: Option[ProxyBwapi.UnitInfo.UnitInfo],
      met: Boolean,
      ashore: Vector[FriendlyUnitInfo]
  ): Vector[FriendlyUnitInfo] = {
    val (witnesses, others) = ashore.partition(d.takes)
    val near                =
      others.filter(_.pixelDistanceCenter(at.center) < 32 * 11).sortBy(_.pixelDistanceCenter(at.center))
    val held                              = near.size >= 10
    val seen                              = target.filter(_.visible)
    def due(u: FriendlyUnitInfo): Boolean = With.framesSince(toldAt.getOrElse(u, -1000)) >= 24 && {
      toldAt(u) = With.frame
      true
    }
    def aims(u: FriendlyUnitInfo): Boolean = seen.exists(t => u.bwapiUnit.getOrderTarget == t.bwapiUnit)
    lazy val middle = others.sortBy(_.pixel.groundPixels(at.center)).apply(others.size / 2)
    witnesses.filter(due).foreach(u =>
      if (held && seen.exists(t => u.pixelDistanceEdge(t) < 40)) {
        if (met && !aims(u)) seen.foreach(t => u.bwapiUnit.attack(t.bwapiUnit))
      } else if (held) u.bwapiUnit.move(at.center.bwapi)
      else if (others.nonEmpty) u.bwapiUnit.move(middle.pixel.bwapi)
    )
    val gunners = if (held && seen.exists(t => met || t.hitPoints >= reserve)) near.take(16) else Vector.empty
    gunners.filter(due).foreach(u => if (!aims(u)) seen.foreach(t => u.bwapiUnit.attack(t.bwapiUnit)))
    // An order to shoot outlives the reason for it, so everybody who shoots at the target is told to stop, not only
    // those chosen for it
    if (!met && seen.exists(_.hitPoints < reserve))
      With.units.ours.filter(u => aims(u) && !d.takes(u)).foreach(_.bwapiUnit.stop())
    if (held && With.frame % 48 < 6) With.logger.debug(
      f"CAMPAIGN on the hill: ${near.size} of ${others.size}, target ${target.map(_.hitPoints).getOrElse(
          -1
        )}, somebody beside it $met, ${witnesses.map(w => w.tile + " " + w.hitPoints + "+" + w.shieldPoints).mkString(", ")}"
    )
    gunners
  }

  protected def drop: Option[Drop]                     = if (Campaign.ferrying) None else drops.lift(index)
  protected def airborne(u: FriendlyUnitInfo): Boolean = drop.exists(d =>
    Campaign.carries(u) || d.leads(u) || u.flying && !With.units.ours.exists(_.unitClass.isTownHall) ||
      (if (d.beach > 0) kept(u) else ready && !u.flying)
  )

  protected def doDrop(
      d: Drop,
      base: Boolean,
      ordered: FriendlyUnitInfo => Boolean,
      precious: FriendlyUnitInfo => Boolean,
      connected: (Pixel, Pixel) => Boolean,
      guns: Seq[(Tile, Int)]
  ): Unit = {
    // They would be off scouting before the first Shuttle is there
    With.blackboard.darkTemplarSquad.set(false)
    With.blackboard.scoutExpansions.set(false)
    Campaign.enlist(
      d.decoys + 1 + d.screen,
      if (base) With.geography.home.center else d.way.headOption.getOrElse(With.geography.home.center)
    )
    val shuttles = With.units.ours.filter(u => Campaign.carries(u) && u.complete).toVector
    val camp     =
      if (base) With.geography.home.center else d.way.headOption.getOrElse(With.geography.home.center)
    // Without a base whoever was left behind at an earlier target stays there; others come to the camp after each one
    val everyone = With.units.ours.filter(u =>
      IsWarrior(u) && u.complete && !u.transport.exists(_.unitClass.isBuilding) && !precious(u) &&
        !ordered(u) &&
        (base || u.loaded || d.way.isEmpty && path.isEmpty ||
          d.beach > 0 && connected(u.pixel, d.targets.head.center) ||
          (if (d.way.isEmpty) path else Vector(d.way.head, d.landing.center)).exists(_.pixelDistance(
            u.pixel
          ) < 32 * (if (d.waits > 0) 5 else 15)))
    ).toVector
    def landed(u: FriendlyUnitInfo): Boolean = d.beach > 0 && !u.loaded && !u.flying &&
      connected(u.pixel, d.targets.head.center)
    val inlanders = everyone.filter(landed)
    val fighters  = everyone.filterNot(landed)
    // Those left behind at an earlier target who can walk to where the ferry comes for them
    val strays = if (d.ferry && With.framesSince(tripAt) < 24 * d.waits) With.units.ours.filter(u =>
      IsWarrior(u) && u.complete && !u.flying && !u.loaded && !precious(u) && !ordered(u) &&
        !everyone.contains(u) && connected(u.pixel, camp)
    ).toVector
    else Vector.empty
    // With a base we make as many Shuttles as the plan asks for; without one, those we have must do. A second load goes
    // with those that are left
    val room   = fighters.filter(!_.flying).map(_.unitClass.spaceRequired).sum
    val decoys = if (base && d.beach > 0 && trip > 0 && !d.full)
      Maff.vmax(1, Maff.vmin(d.decoys, shuttles.size - 1, room / Campaign.transport.spaceProvided - 1))
    // No room for more Dropships beside the army: those we have must do
    else if (base && With.self.isTerran && With.self.supplyUsed200 >= 192 && shuttles.size >= 3)
      Math.min(d.decoys, shuttles.size - 1)
    else if (base && d.beside && d.beach == 0) {
      if (wantedAt < 0) wantedAt = With.frame
      val full = if (trip > 0) d.again else d.decoys
      Maff.vmax(Math.min(11, full), full - 2 * (With.framesSince(wantedAt) / 1200))
    } else if (base) d.decoys else Math.min(d.decoys, shuttles.size - 1)
    val faster = base && !With.self.isZerg && d.speed && Campaign.canMake(Protoss.RoboticsSupportBay) &&
      Campaign.mostLevels(Protoss.ShuttleSpeed) > 0
    val robotics = if (decoys > 4) 2 else 1
    if (base) {
      if (With.self.isTerran) {
        get(robotics, ProxyBwapi.Races.Terran.Starport)
        get(1, ProxyBwapi.Races.Terran.ControlTower)
      } else if (With.self.isZerg) {
        get(1, Zerg.Lair)
        get(Zerg.OverlordDrops)
        if (d.speed) get(Zerg.OverlordSpeed)
      } else if (Campaign.canMake(Campaign.transport)) get(robotics, Protoss.RoboticsFacility)
      if (faster && shuttles.nonEmpty) {
        get(1, Protoss.RoboticsSupportBay)
        get(Protoss.ShuttleSpeed)
      }
      if (d.count > 0) UnitClasses.all.find(_.bwapiType.toString == d.kinds.head).foreach(pump(_, d.count))
      if (With.self.isZerg) get(decoys + 1 + d.screen, Zerg.Overlord)
      else pump(Campaign.transport, decoys + 1, robotics)
    }
    if (path.isEmpty && shuttles.nonEmpty) path = if (d.way.nonEmpty) d.way
    else AirRoute.find(camp, d.targets.head.center, guns, Some(d.landing)).getOrElse(Vector.empty)

    // Without a base nobody new will come before the next target falls, and nothing hurries us
    lazy val rested = d.ferry || (fighters ++ shuttles).filter(u => u.flying || !d.leads(u)).forall(u =>
      u.shieldPoints >= u.unitClass.maxShields * 9 / 10
    )
    val casters = if (d.fakes > 0) everyone.filter(u => Protoss.HighTemplar(u) && !u.loaded) else Vector.empty
    val island  = !connected(camp, d.targets.head.center)
    def there(u: FriendlyUnitInfo): Boolean = !u.loaded &&
      (d.landing.expand(3, 3).contains(u.tile) ||
        island && connected(u.pixel, d.targets.head.center) &&
        (!base ||
          u.pixelDistanceCenter(camp) >
          32 * 30) /* Tanks at home do not count as there, or all would march off on foot */ )
    // Stays felled, even when nobody of ours is left to see it
    if (!d.ferry && (d.targets.size > 1 || drops.size > 1))
      d.targets.filter(t => {
        // Whoever struck the last blow may be dead by the time we look: an empty place in our sight for a second will
        // do as well
        val empty = t.visible &&
          !With.units.enemy.exists(e => e.unitClass.isBuilding && e.pixelDistanceCenter(t.center) < 64)
        if (!empty) emptyAt(t) = With.frame
        !felled.contains(t) && empty &&
        (With.framesSince(emptyAt.getOrElseUpdate(t, With.frame)) > 24 ||
          everyone.exists(u => there(u) && u.pixelDistanceCenter(t.center) < 32 * 8))
      }).foreach(t => {
        felled += t
        With.logger.debug(f"CAMPAIGN nothing stands at $t any more")
      })
    def again(why: String): Unit = {
      droppers = Vector.empty
      ready = false
      trip += 1
      tripAt = With.frame
      wantedAt = -1
      path = Vector.empty
      With.logger.debug(f"CAMPAIGN $why")
    }
    if (index < drops.size - 1 && d.targets.forall(felled.contains)) {
      index += 1
      again(f"drop $index of ${drops.size} is done")
      return
    }
    // Everybody of this load is out: the Shuttles come back for the next
    if (
      d.beach > 0 && droppers.nonEmpty && !droppers.exists(u => u.alive && !landed(u)) &&
      !fighters.exists(u => u.loaded && !path.headOption.exists(_.pixelDistance(u.pixel) < 32 * 12))
    )
      again(f"load $trip of the drop is over, ${inlanders.size} ashore")
    if (
      d.ferry && index < drops.size - 1 && droppers.isEmpty && strays.isEmpty &&
      fighters.count(!_.flying) < Math.max(1, d.after)
    ) {
      index += 1
      again(f"ferry $index of ${drops.size} is over")
      return
    }
    if (
      droppers.nonEmpty && d.beach == 0 && !droppers.exists(_.alive) &&
      (d.worker || !fighters.exists(u => u.loaded || there(u)))
    ) again("the drop failed; getting ready for another")
    val left = d.targets.filterNot(felled.contains)
    if (d.beach > 0) {
      val game = d.hunt.toVector.flatMap(t =>
        With.units.enemy.filter(e => e.alive && e.unitClass.bwapiType == t && e.likelyStillThere)
      )
      quarry = quarry.filter(q => q.alive && game.contains(q)).orElse(Maff.minBy(game)(e =>
        if (inlanders.isEmpty) e.pixelDistanceCenter(d.landing.center)
        else inlanders.map(_.pixel.groundPixels(e.pixel)).min
      ))
      val prey = quarry.map(_.tile).orElse(d.targets.find(t => !felled.contains(t))).getOrElse(d.targets.last)
      val was  = inland
      inland = if (inland) inlanders.size >= d.beach / 4 else inlanders.size >= d.beach
      if (was != inland) With.logger.debug(f"CAMPAIGN ${inlanders.size} ashore " +
        (if (inland) "go for " + prey else "hold the beach"))
      val siege = With.blackboard.siege()
      siege.foreach(s => {
        s.held = trip == 0 && !ready
        s.stay = !inland
        s.backed =
          s.front.forall(f => inlanders.count(_.pixelDistanceCenter(f) < 32 * 8) * 5 >= inlanders.size * 2)
      })
      val front = siege.flatMap(_.front)
      if (!inland) joined = false
      if (
        inland && !joined &&
        (siege.isEmpty || front.exists(f => inlanders.exists(_.pixelDistanceCenter(f) < 32 * 12)))
      ) {
        joined = true
        if (siege.isDefined) With.logger.debug(f"CAMPAIGN ${inlanders.size} ashore go up with the Guardians")
      }
      var gunners = Vector.empty[FriendlyUnitInfo]
      if (d.beside) {
        val target = Maff.minBy(With.units.enemy.filter(e =>
          e.alive && e.unitClass.isBuilding && e.pixelDistanceCenter(prey.center) < 96
        ))(_.pixelDistanceCenter(prey.center))
        // Two of them if there are two: one alone can die before the mission looks, which it does about once a second
        val met = target.exists(t => {
          val (at, away) = inlanders.filter(d.takes).partition(u =>
            Math.abs(u.x - t.x) < 32 * 4 && Math.abs(u.y - t.y) < 32 * 3
          )
          at.nonEmpty && (at.size >= 2 || away.isEmpty)
        })
        Campaign.unfinished = target.filterNot(_ => met).map((_, reserve))
        gunners = if (joined) finish(d, prey, target, met, inlanders) else Vector.empty
        if (With.frame % 240 < 6) target.foreach(t =>
          With.logger.debug(f"CAMPAIGN target ${t.unitClass} ${t.hitPoints}, somebody beside it: $met")
        )
      }
      // Standing still before a Siege Tank only loses time: after a while without getting nearer, on whatever the odds
      val gap = if (inland) inlanders.map(_.pixel.groundPixels(prey.center)).min else Double.MaxValue
      if (!joined || gap < closest - 64) { closest = gap; closerAt = With.frame }
      val press = joined && With.framesSince(closerAt) > 24 * (if (front.isDefined) 60 else 20)
      if (inlanders.nonEmpty) goTo(
        if (joined) front.filter(_ => !press && gap > 32 * 8).getOrElse(prey.center) else d.landing.center,
        boldness = if (press || joined && front.isDefined) 3.0 else if (joined) 2.0 else 1.5
      )
      if (press) With.blackboard.pressOn.set(true)
      if (With.frame % 240 < 6) With.logger.debug("CAMPAIGN inland: " +
        inlanders.groupBy(_.unitClass.toString).map(g => f"${g._1} ${g._2.size}").mkString(", ") +
        "; targets " +
        d.targets.map(t => t.toString + (if (felled.contains(t)) " fell" else "")).mkString(", "))
      val near = inlanders.count(u => !d.takes(u) && u.pixelDistanceCenter(prey.center) < 32 * 10)
      // The bot keeps the cloaked away from whatever may see them. Here they go behind the front of the others, and at
      // the target strike it
      val others = inlanders.filterNot(d.takes)
      strikers = if (joined) inlanders.filter(d.takes) ++ gunners else Vector.empty
      def far(u: FriendlyUnitInfo): Double = u.pixel.groundPixels(prey.center)
      lazy val first                       = others.minBy(far)
      lazy val fight                       = With.units.enemy.exists(e =>
        e.visible && !e.flying && !e.unitClass.isWorker && e.unitClass.attacksGround &&
          e.pixelDistanceCenter(first) < 32 * 9
      )
      // Behind the front in a fight; else on towards the target, but not far ahead: waiting among the others they would
      // stop up a narrow way
      chase = if (quarry.isDefined) Vector(prey)
      else if (others.isEmpty || near >= Math.min(5, (others.size + 1) / 2)) left
      else if (fight) Vector(first.tile)
      else if (strikers.forall(far(_) > far(first) - 32 * 5)) left
      else Vector.empty
      // At home they defend while no army is ashore; after that they wait at the Shuttles
      // Without a base flyers wait at the start: alone over there they only find the guns
      kept =
        (strikers ++ strays ++
          (if (base) Vector.empty
           else With.units.ours.filter(u => u.flying && IsWarrior(u) && !precious(u))) ++
          (if (ready || inlanders.nonEmpty) fighters.filterNot(_.flying) else Vector.empty)).toSet
    }

    if (!ready) {
      val seats  = (if (d.worker) decoys else decoys + 1) * Campaign.transport.spaceProvided
      val raided = With.units.enemy.exists(e =>
        e.visible && !IsBuilding(e) && !e.unitClass.isWorker && e.unitClass.attacksGround &&
          With.geography.ourBases.exists(b => e.pixelDistanceCenter(b.heart.center) < 32 * 25)
      )
      // Somebody out of reach may prowl near the base for ever: after half a minute of that, go all the same
      if (!raided) quietAt = With.frame
      val calm = !raided || inlanders.nonEmpty || With.framesSince(quietAt) > 24 * 30
      ready =
        (d.beach == 0 || trip == 0 || d.full || With.blackboard.siege().isEmpty || room >= 64) &&
          shuttles.size >
          decoys +
          (if (trip > 0) 0 else d.screen) &&
          (d.beach == 0 || trip > 0 || With.blackboard.siege().forall(s =>
            With.units.ours.count(u => Zerg.Guardian(u) && u.complete) >= s.guardians
          )) &&
          (!base || !With.self.isZerg || !d.speed || With.self.getUpgradeLevel(Zerg.OverlordSpeed) > 0) &&
          path.nonEmpty && strays.isEmpty &&
          (if (base) calm && room >= seats &&
           (trip > 0 && d.beach > 0 || fighters.count(d.takes) >= d.count) &&
           (!faster || With.self.getUpgradeLevel(Protoss.ShuttleSpeed) > 0)
           else room > 0 && fighters.count(!_.flying) >= d.after && With.frame > 48 && rested &&
           (d.fakes == 0 || casters.isEmpty && With.framesSince(tripAt) > 24 * 120 ||
             casters.nonEmpty && casters.map(_.energy / 100).sum * 2 >= d.fakes ||
             casters.nonEmpty && casters.forall(_.energy >= 200)))
      status(f"Getting ready to drop: ${shuttles.size} Shuttles, $room of $seats seats taken")
      // Those who are to fly come before any other army
      if (base) {
        if (d.count > 0 && d.after == 0) {
          pumpGasPumps()
          get(1, Protoss.CyberneticsCore)
          get(4, Protoss.Gateway)
        } else homework()
      }
      if (!ready) {
        if (strays.nonEmpty && path.nonEmpty) With.blackboard.airlift.set(Some(Airlift(
          Seq.empty,
          path,
          ashore = strays,
          prey = Vector(path.head.tile),
          trip = trip,
          park = Some(path.last)
        )))
        else if (strikers.nonEmpty && path.nonEmpty) With.blackboard.airlift.set(Some(Airlift(
          Seq.empty,
          path,
          led = d.beach > 0 && d.beside,
          ashore = strikers,
          prey = (if (d.beach > 0) chase else left),
          trip = trip
        )))
        else if (!base && path.nonEmpty) With.blackboard.airlift.set(Some(Airlift(
          Seq.empty,
          path,
          park = Some(if (d.ferry) path.last else path.head),
          trip = trip
        )))
        return
      }
      var space = Campaign.transport.spaceProvided
      val able  =
        (if (base) With.units.ours else fighters).filter(u => u.complete && d.takes(u) && !landed(u)).toVector
      // When all of the wanted kind are ashore, others fill the last Shuttle
      droppers = (if (able.isEmpty && d.beach > 0) fighters.filterNot(_.flying) else able).sortBy(
        _.pixelDistanceCenter(camp)
      ).take(d.most).takeWhile(u => { space -= u.unitClass.spaceRequired; space >= 0 })
      With.logger.debug(f"CAMPAIGN drops ${droppers.map(_.unitClass).mkString(", ")} at ${d.landing}")
    }
    if (base) homework()
    val staying = fighters.filter(u => d.takes(u) && !droppers.contains(u) && !there(u)).sortBy(u =>
      (!u.loaded, u.id)
    ).drop(d.spare - droppers.size).toSet
    val escorts = fighters.filterNot(u =>
      u.flying || Protoss.HighTemplar(u) && d.fakes > 0 || staying.contains(u) ||
        d.reserve.contains(u.unitClass.bwapiType.toString) || droppers.contains(u) || there(u)
    ).sortBy(u =>
      if (d.beach > 0) (d.takes(u), -u.unitClass.spaceRequired, u.id)
      else (!d.takes(u), u.unitClass.spaceRequired, u.id)
    )
    // One Shuttle fetches them, trip after trip, unless the plan says more: whichever hovers empty over there is shot
    fetchers = fetchers.filter(_.alive)
    if (d.ferry && fetchers.size < Math.min(shuttles.size, d.decoys + 1)) fetchers =
      shuttles.sortBy(s => (s.loadedUnits.isEmpty, s.pixelDistanceCenter(path.head))).take(d.decoys + 1).toSet
    val crew = if (d.ferry) Some(fetchers) else None
    // Without a base Shuttles are few: the best of those who wait get the seats, not whoever stands nearest
    var free = (shuttles.count(!_.bwapiUnit.isHallucination) - 1) * Campaign.transport.spaceProvided -
      escorts.filter(_.loaded).map(_.unitClass.spaceRequired).sum
    With.blackboard.airlift.set(Some(Airlift(
      droppers.filter(u => u.alive && !there(u)),
      path,
      decoys = decoys,
      zone = Some(d.landing),
      guards = if (base) escorts
      else escorts.takeWhile(u => u.loaded || { free -= u.unitClass.spaceRequired; free >= 0 }),
      gather = d.gather,
      ashore = if (d.beach > 0) strikers
      else With.units.ours.filter(u =>
        u.complete && (IsWarrior(u) && (!u.flying || d.leads(u)) || droppers.contains(u)) && there(u)
      ).toVector,
      prey = (if (d.beach > 0) chase else left),
      last = if (d.worker) 0 else 16,
      trip = trip,
      casters = casters,
      crew = crew,
      fakes = Math.max(4, d.fakes),
      rush = d.rush,
      led = d.beach > 0 && d.beside,
      screen = d.screen,
      witness = if (d.beside && d.beach == 0) With.units.ours.filter(u => d.takes(u)).toSet else Set.empty,
      hunt = d.hunt,
      hasty = d.beach > 0 || !base,
      vanguard = With.units.ours.filter(u => u.complete && d.leads(u) && !there(u)).toVector
    )))
    status(f"Dropping: ${droppers.count(u => u.alive && there(u))} there")
  }
}
