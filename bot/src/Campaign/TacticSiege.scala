package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile}
import Micro.Actions.Action
import ProxyBwapi.Races.Zerg
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Tactics.Tactic
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** "rush" in "guest": he is aboard before they set out and flies among them. At the end of the route the Guardians
  * shoot at nothing but the target, down to its last 600 health, and at that too once he stands beside it. They do not
  * last long enough there to clear the place first.
  */
case class Guest(unit: String, waitAt: Tile, to: Tile, target: String, rush: Boolean = false) {
  def is(u: FriendlyUnitInfo): Boolean = u.unitClass.bwapiType.toString == unit
}

/** From "siege" in plans/<mission>.json: Guardians take a base apart from its edge. They reach farther than any Photon
  * Cannon, so whoever always shoots at what is nearest is never in reach of the next one behind it. They begin once all
  * places of "conquer" have fallen. Once they are out, the army goes where they are.
  *
  *   guardians  how many set out together; below a third of that they go home and wait for more
  *   leave      the frame at which they set out with what there is, if it is at least a third
  *   with       how many escorts must be there too, before they set out
  *   muster     [[x,y]] where they gather
  *   way        [[x,y],...] places to pass from home to the muster, round what shoots at the sky
  *   route      [[x,y],...] places to pass on the way to the edge of the base
  *   escorts    BWAPI unit types that stay under them, against whatever flies and whoever comes near; Mutalisks if
  *              left out
  *   once       with too few left the escorts fight on with the army, and there is no second siege
  *   hunt       a unit type that comes before all that cannot shoot at them, such as people who must die
  *   sweep      [[x,y],...] places to pass by turns while nothing they know of is left
  *   pass       on the way nobody stops to shoot: else the Guardians linger at every Sunken Colony beside the way
  *   regroup    those places of the route where they wait until as many as set out are together again, for four
  *              minutes at most
  *   road       [[x,y],...] from the end of the route to the target, places some six tiles apart. From there on the
  *              Guardians shoot only at what is armed and near these, and at the target: else they would leave the
  *              road for every building in sight, away from the army
  *   guest      {"unit", "wait": [x,y], "to": [x,y], "target": BWAPI type}: a building that counts only if one of this
  *              kind stands beside it when it falls. An Overlord brings one of them behind the Guardians to "wait", and
  *              on to "to" once it is quiet there; until he stands beside it nobody shoots at it, for the Overmind
  *              comes back to life without him
  */
case class Siege(
    guardians: Int,
    muster: Tile,
    route: Vector[Tile],
    escorts: Set[String],
    company: Int = 0,
    leave: Int = Int.MaxValue,
    way: Vector[Tile] = Vector.empty,
    once: Boolean = false,
    hunt: Option[String] = None,
    sweep: Vector[Tile] = Vector.empty,
    guest: Option[Guest] = None,
    pass: Boolean = false,
    regroup: Set[Tile] = Set.empty,
    road: Vector[Tile] = Vector.empty
) {

  /** Where the Guardians are, once they have set out. */
  var front: Option[Pixel] = None

  /** "once" in the plan: with the Guardians gone their escorts fight on as part of the army, instead of walking home
    * from an open ramp.
    */
  var over = false

  /** What the mission wants destroyed, kept up to date by MissionPlanner. */
  var targets: Vector[Pixel] = Vector.empty

  /** The Overlord that brings the guest. */
  var carrier: Option[FriendlyUnitInfo] = None

  /** With "rush" up to three of them, four guests in each. */
  var fleet: Vector[FriendlyUnitInfo]     = Vector.empty
  def takes(u: FriendlyUnitInfo): Boolean = Zerg.Guardian(u) ||
    escorts.contains(u.unitClass.bwapiType.toString) || (front.isDefined || boarding) &&
    (guest.exists(_.is(u)) || carrier.contains(u) || fleet.contains(u))

  /** They wait at home until the first load of those who go up with them is ready. */
  var held = false

  /** They wait at the end of the route until enough of the others are ashore. */
  var stay = false

  /** Whether the army is with them: along the road they do not leave it behind, for alone they die on the way. */
  var backed = true

  /** The guest goes aboard. */
  var boarding = false
}
object Siege {
  def read(plan: Option[Json]): Option[Siege] = plan.flatMap(p => Option(p.at("siege"))).map(j =>
    Siege(
      j.at("guardians").asInteger.intValue,
      Goal.tiles(j.at("muster")).head,
      Goal.tiles(j.at("route")),
      Option(j.at("escorts")).map(_.asJsonList.asScala.map(_.asString).toSet).getOrElse(Set("Zerg_Mutalisk")),
      Option(j.at("with")).map(_.asInteger.intValue).getOrElse(0),
      Option(j.at("leave")).map(_.asInteger.intValue).getOrElse(Int.MaxValue),
      Goal.tiles(j.at("way")),
      j.has("once"),
      Option(j.at("hunt")).map(_.asString),
      Goal.tiles(j.at("sweep")),
      Option(j.at("guest")).map(g => {
        def at(k: String) = Goal.tiles(Json.array(g.at(k))).head
        Guest(g.at("unit").asString, at("wait"), at("to"), g.at("target").asString, g.has("rush"))
      }),
      j.has("pass"),
      Goal.tiles(j.at("regroup")).toSet,
      Goal.tiles(j.at("road"))
    )
  )
}

/** The last seconds of a "rush", with orders on every frame, for the tactic itself runs only every ten to thirty. The
  * mission looks only once in some thirty frames whether a Dark Templar stands beside the Overmind, and it comes back
  * to life if he is dead by then. So all hold their fire while it still lives through two volleys, until two of them
  * stand beside it, or one for three seconds.
  */
object Climax {
  var target: Option[UnitInfo]                   = None
  var flock: Vector[FriendlyUnitInfo]            = Vector.empty
  var guest: Option[Guest]                       = None
  var fleet: Vector[FriendlyUnitInfo]            = Vector.empty
  var holding                                    = false
  private var metAt                              = 0
  private val ordered                            = new mutable.HashMap[Int, Int]
  def beside(u: UnitInfo, at: UnitInfo): Boolean = Math.abs(u.x - at.x) < 32 * 4 &&
    Math.abs(u.y - at.y) < 32 * 3

  private def due(u: FriendlyUnitInfo, every: Int): Boolean =
    With.framesSince(ordered.getOrElse(u.id, -1000)) >= every && {
      ordered(u.id) = With.frame
      true
    }

  def clear(): Unit = {
    target = None
    holding = false
    metAt = 0
  }

  def onFrame(): Unit = target.filter(t => t.alive && t.visible).foreach(t =>
    guest.foreach(g => {
      val alive = flock.filter(_.alive)
      val near = alive.filter(u => u.pixelDistanceEdge(t) < 32 * (if (u.unitClass == Zerg.Guardian) 9 else 6))
      val volley = near.map(u => if (u.unitClass == Zerg.Guardian) 19 else 8).sum
      val guests = With.units.ours.filter(u =>
        g.is(u) && u.complete && !u.loaded && u.pixelDistanceCenter(t) < 32 * 10
      ).toVector
      val seats = fleet.filter(_.alive).map(_.loadedUnits.count(g.is)).sum
      val there = guests.count(beside(_, t))
      if (there == 0) metAt = 0 else if (metAt == 0) metAt = With.frame
      val ready = there >= 2 || there == 1 && (With.framesSince(metAt) > 72 || guests.size + seats == 1)
      val was   = holding
      holding = !ready && t.hitPoints < 100 + 2 * volley
      if (was != holding) ordered.clear()
      // Whoever can see the Dark Templar is the best thing to shoot at meanwhile
      lazy val eyes = With.units.enemy.filter(e =>
        e.visible && e.alive && e != t && !e.invincible && (e.unitClass.isDetector || e.canAttackAir) &&
          e.pixelDistanceCenter(t) < 32 * 13
      ).toVector
      alive.filter(u => u.pixelDistanceEdge(t) < 32 * 12).foreach(u => {
        val body = u.bwapiUnit
        val on   = body.getOrderTarget == t.bwapiUnit || body.getTarget == t.bwapiUnit
        if (holding && on) {
          if (due(u, 6)) Maff.minBy(eyes.filter(e => u.unitClass != Zerg.Guardian || !e.flying))(e =>
            u.pixelDistanceEdge(e) - (if (e.unitClass.isDetector) 200 else 0)
          ).map(e => body.attack(e.bwapiUnit)).getOrElse(body.stop())
        } else if (!holding && !on && !body.isAttackFrame && due(u, 12)) body.attack(t.bwapiUnit)
      })
      guests.foreach(u =>
        if (due(u, 8)) {
          if (!beside(u, t) || u.pixelDistanceEdge(t) > 24) u.bwapiUnit.move(t.pixel.bwapi)
          else if (holding) u.bwapiUnit.holdPosition()
          else if (u.bwapiUnit.getOrderTarget != t.bwapiUnit) u.bwapiUnit.attack(t.bwapiUnit)
        }
      )
      if (guests.nonEmpty && With.frame % 8 == 0)
        With.logger.debug(f"CAMPAIGN climax: target ${t.hitPoints}, ${near.size} near, volley $volley, " +
          (if (holding) "holding fire" else "firing") + f", $there beside, $seats aboard; "
          + guests.map(u => f"${u.x},${u.y} ${u.hitPoints}+${u.shieldPoints}").mkString("; ") +
          " | seen by " + With.units.enemy.filter(e =>
            e.visible && e.alive && e.unitClass.isDetector &&
              guests.exists(_.pixelDistanceCenter(e) < 32 * 11)
          ).map(e => e.unitClass + " " + e.tile).mkString(", ")
          + " | shot at by " + With.units.enemy.filter(e =>
            e.visible && guests.exists(u => e.bwapiUnit.getOrderTarget == u.bwapiUnit)
          ).map(e => e.unitClass + " " + e.tile).mkString(", "))
    })
  )
}

/** Carries out the blackboard's siege. */
class TacticSiege extends Tactic {
  private var out      = false
  private var step     = 0
  private var mile     = 0
  private var grownAt  = 0
  private var backedAt = 0
  private var told     = -1000
  private val passed   = new mutable.HashMap[FriendlyUnitInfo, Int]
  private val joined   = new mutable.HashSet[FriendlyUnitInfo]
  private val empty    = new mutable.HashSet[Pixel]

  /** Without those about to change into something else. */
  private def takers: Vector[FriendlyUnitInfo] = With.blackboard.siege().map(s =>
    With.units.ours.filter(u =>
      u.complete && s.takes(u) &&
        !(u.intent.toTrain.isDefined && With.framesSince(u.intent.frameCreated) < 48)
    ).toVector
  ).getOrElse(Vector.empty)
  override def units: Seq[FriendlyUnitInfo] = takers
  private var ranAt, gap                    = 0
  override def launch(): Unit               = With.blackboard.siege().foreach(s => {
    if (ranAt > 0) gap = Math.max(gap, With.framesSince(ranAt))
    ranAt = With.frame
    val (heavy, light) = takers.filterNot(u =>
      s.carrier.contains(u) || s.fleet.contains(u) || s.guest.exists(_.is(u))
    ).partition(u => Zerg.Guardian(u))
    val near = heavy.count(_.pixelDistanceCenter(s.muster.center) < 32 * 8)
    s.boarding = s.guest.exists(_.rush) && (out || near >= s.guardians - 4)
    if (
      !out && !s.held &&
      (With.frame >= s.leave && near >= Math.max(2, s.guardians / 3) ||
        near >= s.guardians && light.count(_.pixelDistanceCenter(s.muster.center) < 32 * 10) >= s.company) &&
      (!s.guest.exists(_.rush) ||
        aboard(s) >= Math.max(1, invited(With.units.ours.count(u => s.guest.exists(_.is(u)) && u.complete))))
    ) {
      out = true
      step = 0
      mile = 0
      waitsAt = -1
      With.logger.debug(f"CAMPAIGN siege: $near Guardians and ${light.size} escorts set out")
    }
    if (out && heavy.size < Math.max(2, s.guardians / 3)) {
      out = false
      s.over = s.once
      With.logger.debug(f"CAMPAIGN siege: ${heavy.size} Guardians go home")
    }
    growGuardian(s, heavy, light)
    // Those who come later go to the muster first and follow from there; the front is where most of the others are
    if (!out) joined.clear()
    takers.filter(u =>
      u.pixelDistanceCenter(s.muster.center) < 32 * 8 || s.front.exists(u.pixelDistanceCenter(_) < 32 * 9)
    ).foreach(joined += _)
    // The next place on the way to the muster
    def toMuster(u: FriendlyUnitInfo): Pixel = {
      var i = passed.getOrElse(u, 0)
      while (i < s.way.size && u.pixelDistanceCenter(s.way(i).center) < 96) i += 1
      passed(u) = i
      if (u.flying) s.way.lift(i).map(_.center).getOrElse(s.muster.center) else s.muster.center
    }
    val gone  = heavy.filter(joined.contains)
    val front = if (out)
      Maff.minBy(gone)(g => gone.map(_.pixelDistanceCenter(g)).sum).map(_.pixel).getOrElse(s.muster.center)
    else s.muster.center
    s.front = if (out) Some(front) else None
    val group = heavy.filter(_.pixelDistanceCenter(front) < 32 * 9)
    while (
      out && step < s.route.size && front.pixelDistance(s.route(step).center) < 32 * 4 &&
      !waits(s, group.size, light.count(_.pixelDistanceCenter(front) < 32 * 12))
    ) step += 1
    s.targets.foreach(t =>
      if (
        t.tile.visible &&
        !With.units.enemy.exists(e => e.unitClass.isBuilding && e.alive && e.pixelDistanceCenter(t) < 64)
      ) empty += t
    )
    val walking = out && step >= s.route.size && s.road.nonEmpty
    if (s.backed || !walking || s.stay) backedAt = With.frame
    val alonePast = walking && With.framesSince(backedAt) > 0 && With.framesSince(backedAt) < 24 * 40
    while (
      walking && !s.stay && !alonePast && mile < s.road.size &&
      front.pixelDistance(s.road(mile).center) < 32 * 4
    ) mile += 1
    def matters(e: UnitInfo): Boolean = !walking || s.targets.exists(_.pixelDistance(e.pixel) < 64) ||
      (e.canAttackGround || e.canAttackAir || e.unitClass.bwapiType == bwapi.UnitType.Terran_Bunker) &&
      (s.stay || s.road.exists(_.center.pixelDistance(e.pixel) < 32 * 9))
    val goal = if (!out) s.muster.center
    else if (alonePast) front
    else s.route.lift(step).orElse(s.route.lastOption.filter(_ => s.stay)).orElse(s.road.lift(mile)).map(
      _.center
    ).orElse(Maff.minBy(s.targets.filterNot(empty.contains))(_.pixelDistance(front))).orElse(turn(
      s,
      front
    )).getOrElse(front)
    val seen =
      With.units.enemy.filter(e => e.visible && e.alive && !e.invincible && !e.effectivelyCloaked).toVector
    val towers = With.units.enemy.filter(e =>
      e.alive && e.likelyStillThere && e.unitClass.isBuilding && e.canAttackAir
    ).toVector
    val alone =
      s.guest.flatMap(g => With.units.enemy.find(e => e.alive && e.unitClass.bwapiType.toString == g.target))
    val met = alone.filter(a =>
      a.visible && s.guest.exists(g => With.units.ours.exists(u => g.is(u) && !u.loaded && beside(u, a)))
    )
    s.guest.foreach(g =>
      if (g.rush) ride(s, g, alone, front) else host(s, g, alone, front, group.size, seen, towers)
    )
    val rushing = out && step >= s.route.size && s.guest.exists(_.rush)
    val strike  = if (rushing) alone.filter(a => a.visible && !Climax.holding) else None
    if (rushing) {
      Climax.target = alone
      Climax.guest = s.guest
      Climax.fleet = s.fleet
      Climax.flock = (heavy ++ light.filter(_.flying)).filter(joined.contains)
    } else Climax.clear()
    heavy.foreach(g => {
      if (strike.isDefined && joined.contains(g))
        g.intend(this).setCanFlee(false).setAction(new Shoot(strike.get, only = true))
      else if (!rushing && met.exists(g.pixelDistanceEdge(_) < 32 * 16))
        g.intend(this).setCanFlee(false).setAction(new Shoot(met.get))
      else {
        val foes = seen.filter(e =>
          !alone.contains(e) && !Campaign.spares(e) && matters(e) && !e.flying &&
            g.pixelDistanceEdge(e) < 32 * 12
        )
        // Who can hurt us comes first, but only from where we stand
        val prey = Maff.minBy(foes.filter(e =>
          e.canAttackAir && !e.unitClass.isBuilding && g.pixelDistanceEdge(e) < 32 * 8
        ))(_.pixelDistanceEdge(g)).orElse(Maff.minBy(
          foes.filter(e => s.hunt.isDefined && e.canAttackAir)
        )(_.pixelDistanceEdge(g))).orElse(Maff.minBy(foes.filter(e =>
          s.hunt.contains(e.unitClass.bwapiType.toString)
        ))(_.pixelDistanceEdge(g))).orElse(Maff.minBy(foes)(_.pixelDistanceEdge(g)))
        val lost = out && g.pixelDistanceCenter(front) > 32 * 9
        // A target never seen yet counts as not visible
        def passes = s.pass && out &&
          (step < s.route.size || s.guest.exists(_.rush) && !alone.exists(_.visible))
        g.intend(this).setCanFlee(false).setAction(if (
          prey.isDefined && !passes && !(lost && g.pixelDistanceEdge(prey.get) > 32 * 8)
        ) new Shoot(prey.get)
        else new Go(if (!joined.contains(g)) toMuster(g) else if (lost) front else goal))
      }
    })
    val passing    = s.pass && out && step < s.route.size
    lazy val shots = seen.filter(e =>
      !e.flying && e.canAttackGround && e.pixelDistanceCenter(front) < 32 * 8 && !e.unitClass.isBuilding
    )
    val prey = Maff.minBy(seen.filter(e =>
      (e.flying || e.canAttackAir && !e.unitClass.isBuilding) && !Zerg.Overlord(e) &&
        e.pixelDistanceCenter(front) < 32 * (if (passing) 7 else 12)
        && !towers.exists(t => t.pixelDistanceCenter(e) < 32 * 8)
    ))(_.pixelDistanceCenter(front))
    // On foot each takes who is nearest to him, those who fly first; and those who come later join the others before
    // they fight
    light.foreach(m => {
      val foe = if (strike.isDefined && m.flying && joined.contains(m)) strike
      else if (!rushing && met.exists(m.pixelDistanceEdge(_) < 32 * 16)) met
      else if (m.flying) prey
      else Maff.minBy(seen.filter(e => e.flying && !Zerg.Overlord(e) && m.pixelDistanceEdge(e) < 32 * 7))(
        _.pixelDistanceEdge(m)
      ).orElse(prey.filter(_.flying)).orElse(Maff.minBy(shots)(_.pixelDistanceEdge(m)))
      m.intend(this).setCanFlee(false).setAction(if (foe.isDefined && m.pixelDistanceCenter(front) < 32 * 15)
        new Shoot(foe.get, only = strike.isDefined && foe == strike)
      else new Go(if (joined.contains(m)) front else toMuster(m)))
    })
    if (With.framesSince(told) > 120 && (out || heavy.size > 2)) {
      told = With.frame
      With.logger.debug(f"CAMPAIGN siege: ${heavy.size} Guardians (${group.size} together, health ${heavy.map(
          _.hitPoints
        ).sum}) and ${light.size} escorts at ${front.tile}, ${if (out) "on the way"
        else "waiting"} to ${goal.tile}, ${s.targets.size - empty.size} places left, longest gap $gap | near "
        + seen.filter(_.pixelDistanceCenter(front) < 32 * 12).groupBy(_.unitClass.toString).map(g =>
          g._1 + " " + g._2.size
        ).mkString(", ") + prey.map(p => " | prey " + p.unitClass).getOrElse(""))
    }
  })

  /** While they wait at home for their guests, Mutalisks at the muster become the Guardians that are missing. */
  private def growGuardian(
      s: Siege,
      heavy: Vector[FriendlyUnitInfo],
      light: Vector[FriendlyUnitInfo]
  ): Unit = {
    // A Mutalisk with the money and the Greater Spire there does not always become a Guardian by the usual way, so tell
    // it to
    if (
      !out && s.held && With.framesSince(grownAt) >= 48 && With.self.minerals >= 50 && With.self.gas >= 100 &&
      With.units.ours.exists(u => u.complete && u.unitClass.bwapiType == bwapi.UnitType.Zerg_Greater_Spire)
      && heavy.size + With.units.ours.count(_.unitClass.bwapiType == bwapi.UnitType.Zerg_Cocoon) <
        s.guardians + 3
    )
      Maff.minBy(light.filter(u => Zerg.Mutalisk(u)))(_.pixelDistanceCenter(s.muster.center)).foreach(u => {
        grownAt = With.frame
        val taken = u.bwapiUnit.morph(bwapi.UnitType.Zerg_Guardian)
        With.logger.debug(
          f"CAMPAIGN siege: ${u.unitClass} ${u.tile} becomes a Guardian: $taken, order ${u.order}, can ${u.bwapiUnit.canMorph(bwapi.UnitType.Zerg_Guardian)}"
        )
      })
  }

  private def beside(u: FriendlyUnitInfo, at: UnitInfo): Boolean = Math.abs(u.x - at.x) < 32 * 4 &&
    Math.abs(u.y - at.y) < 32 * 3

  private var arrivedAt = 0
  private val setDownAt = new mutable.HashMap[FriendlyUnitInfo, Int]
  private var going     = false
  private def host(
      s: Siege,
      g: Guest,
      target: Option[UnitInfo],
      front: Pixel,
      guards: Int,
      seen: Vector[UnitInfo],
      towers: Vector[UnitInfo]
  ): Unit = if (!out) { arrivedAt = 0; going = false }
  else {
    val guests = With.units.ours.filter(u => g.is(u) && u.complete).toVector
    val ashore = guests.filter(u => !u.loaded && u.pixelDistanceCenter(g.to.center) < 32 * 12)
    ashore.foreach(u =>
      u.intend(this).setCanFlee(false).setAction(if (target.exists(t => t.visible && beside(u, t)))
        new Shoot(target.get)
      else new Go(target.map(_.pixel).getOrElse(g.to.center), 16))
    )
    if (!s.carrier.exists(_.alive)) {
      going = false
      s.carrier = Maff.minBy(With.units.ours.filter(u => Zerg.Overlord(u) && u.complete && guests.nonEmpty))(
        o => (o.loadedUnits.isEmpty, guests.map(_.pixelDistanceCenter(o)).min)
      )
    }
    val near = target.exists(_.pixelDistanceCenter(front) < 32 * 12)
    if (near && arrivedAt == 0) arrivedAt = With.frame
    val armed = seen.count(e =>
      e.canAttackAir && !e.unitClass.isBuilding && e.pixelDistanceCenter(g.to.center) < 32 * 9
    )
    val guns  = towers.count(_.pixelDistanceCenter(g.to.center) < 32 * 8)
    val quiet = near && guards >= 4 && guns == 0 && armed <= 3 ||
      arrivedAt > 0 && near && With.framesSince(arrivedAt) > 24 * 120 && guns <= 1
    s.carrier.foreach(o => {
      val full = o.loadedUnits.exists(g.is)
      if (full && quiet && o.pixelDistanceCenter(g.waitAt.center) < 32 * 5 && !going) {
        going = true
        With.logger.debug(
          f"CAMPAIGN siege: the guest goes in, $armed who shoot at the sky and $guns guns there"
        )
      }
      if (!full) going = false
      val spare = guests.filter(u => !u.loaded && !ashore.contains(u))
      if (!full && ashore.isEmpty && spare.nonEmpty)
        Maff.minBy(spare)(_.pixelDistanceCenter(o)).foreach(u => {
          u.intend(this).setAction(new Go(o.pixel))
          o.intend(this).setCanFlee(false).setAction(new Fetch(u))
        })
      else o.intend(this).setCanFlee(false).setAction(if (
        full && going && o.pixelDistanceCenter(g.to.center) < 40
      ) new SetDown
      else new Go(
        if (going) g.to.center
        else {
          // Along the way of the others, as far as the place to wait
          val way  = s.route.take(s.route.indexOf(g.waitAt) + 1)
          val next = way.indices.reverse.find(i => o.pixelDistanceCenter(way(i).center) < 32 * 4).map(_ +
            1).getOrElse(way.indices.minBy(i => o.pixelDistanceCenter(way(i).center)))
          way.lift(Math.min(next, Math.max(0, step - 1))).getOrElse(g.waitAt).center
        },
        16
      ))
    })
    if (With.framesSince(hostedAt) > 120) {
      hostedAt = With.frame
      With.logger.debug(
        f"CAMPAIGN siege guest: ${guests.map(u => u.tile + (if (u.loaded) " aboard" else "")).mkString(", ")}, Overlord ${s.carrier.map(
            o => o.tile + " " + o.hitPoints
          ).getOrElse("none")}, going $going, there ${ashore.size}, target ${target.map(t =>
            t.hitPoints + " seen " + t.visible
          ).getOrElse("none")}, armed $armed guns $guns"
      )
    }
  }

  private var hostedAt              = 0
  private def aboard(s: Siege): Int =
    s.fleet.filter(_.alive).map(_.loadedUnits.count(u => s.guest.exists(_.is(u)))).sum

  /** How many of so many go: one or two stay at home, for without any the mission is lost. */
  private def invited(guests: Int): Int = Math.min(12, guests - (if (guests >= 6) 2 else 1))
  private def ride(s: Siege, g: Guest, target: Option[UnitInfo], front: Pixel): Unit = if (s.boarding) {
    val guests = With.units.ours.filter(u => g.is(u) && u.complete).toVector
    val ashore = guests.filter(u => !u.loaded && u.pixelDistanceCenter(g.to.center) < 32 * 14)
    ashore.foreach(u =>
      u.intend(this).setCanFlee(false).setAction(if (target.exists(_.visible)) new Led
      else new Go(target.map(_.pixel).getOrElse(g.to.center), 16))
    )
    s.fleet = s.fleet.filter(_.alive)
    if (!out || s.fleet.isEmpty) while (
      s.fleet.size < (invited(guests.size) + 3) / 4 && Maff.minBy(With.units.ours.filter(o =>
        Zerg.Overlord(o) && o.complete && !s.fleet.contains(o) &&
          (o.loadedUnits.isEmpty || o.loadedUnits.exists(g.is))
      ))(o => (if (o.loadedUnits.isEmpty) 1e6 else 0.0) + guests.map(_.pixelDistanceCenter(o)).min).exists(
        o => { s.fleet :+= o; true }
      )
    ) {}
    var spare = guests.filter(u => !u.loaded && !ashore.contains(u)).sortBy(_.pixelDistanceCenter(
      s.muster.center
    )).take(Math.max(0, invited(guests.size) - aboard(s) - ashore.size))
    if (
      !going && out && aboard(s) > 0 && step >= s.route.size &&
      target.exists(t => t.visible && t.hitPoints < 1400)
    ) /* Not earlier, as they do not live long there */ {
      going = true
      With.logger.debug(
        f"CAMPAIGN siege: ${aboard(s)} guests go in, the target has ${target.map(_.hitPoints).getOrElse(0)}"
      )
    }
    if (!out || aboard(s) == 0) going = false
    s.fleet.foreach(o => {
      if (spare.nonEmpty && o.loadedUnits.size < 4 && !out)
        Maff.minBy(spare)(_.pixelDistanceCenter(o)).foreach(u => {
          spare = spare.filterNot(_ == u)
          u.intend(this).setCanFlee(false).setAction(new Go(o.pixel))
          o.intend(this).setCanFlee(false).setAction(new Fetch(u))
        })
      else o.intend(this).setCanFlee(false).setAction(if (going && o.pixelDistanceCenter(g.to.center) < 40)
        new SetDown
      else new Go(if (going) g.to.center else if (out) front else s.muster.center, 16))
    })
    if (With.framesSince(hostedAt) > 120) {
      hostedAt = With.frame
      With.logger.debug(f"CAMPAIGN siege guest: ${guests.map(u =>
          u.tile + (if (u.loaded) " aboard" else "")
        ).mkString(", ")}, Overlords ${s.fleet.map(o => o.tile + " " + o.hitPoints).mkString(
          ", "
        )}, going $going, there ${ashore.size}, target ${target.map(t => t.hitPoints + " seen " + t.visible).getOrElse("none")}")
    }
  }

  /** Climax gives him his orders. */
  private class Led extends Action { override protected def perform(u: FriendlyUnitInfo): Unit = {} }
  private val fetchedAt = new mutable.HashMap[FriendlyUnitInfo, Int]
  private class Fetch(who: FriendlyUnitInfo) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit =
      if (With.framesSince(fetchedAt.getOrElse(u, -1000)) > 24 || u.bwapiUnit.isIdle) {
        fetchedAt(u) = With.frame
        u.bwapiUnit.load(who.bwapiUnit)
      } // Units take turns to think, so no fixed frame will do: one that divides by 24 may never be theirs
  }

  private class SetDown extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit =
      if (With.framesSince(setDownAt.getOrElse(u, -1000)) > 72) {
        setDownAt(u) = With.frame
        With.logger.debug(
          f"CAMPAIGN siege: sets the guest down at ${u.tile}, order taken ${u.bwapiUnit.unloadAll(u.pixel.bwapi)}"
        )
      }
  }

  private var waitsAt    = -1
  private var waitsSince = 0

  /** At a place of "regroup" with too few together. */
  private def waits(s: Siege, heavy: Int, light: Int): Boolean = s.regroup.contains(s.route(step)) && {
    if (waitsAt != step) {
      waitsAt = step
      waitsSince = With.frame
      With.logger.debug(
        f"CAMPAIGN siege: $heavy Guardians and $light escorts gather again at ${s.route(step)}"
      )
    }
    val more = (heavy < s.guardians || light < s.company) && With.framesSince(waitsSince) < 24 * 240
    if (!more)
      With.logger.debug(f"CAMPAIGN siege: $heavy Guardians and $light escorts go on from ${s.route(step)}")
    more
  }

  private var place                                       = 0
  private def turn(s: Siege, front: Pixel): Option[Pixel] = if (s.sweep.isEmpty) None
  else {
    if (front.pixelDistance(s.sweep(place % s.sweep.size).center) < 32 * 3) place += 1
    Some(s.sweep(place % s.sweep.size).center)
  }

  private class Shoot(foe: UnitInfo, only: Boolean = false) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit =
      if (!(Climax.holding && Climax.target.contains(foe))) {
        // One who already shoots at something in reach finishes it
        val now = Option(u.bwapiUnit.getOrderTarget).filter(t =>
          t.exists && t.getPlayer.isEnemy(With.game.self) && u.bwapiUnit.isInWeaponRange(t) && !only &&
            (t.getType.isBuilding == foe.unitClass.isBuilding || !t.getType.isBuilding)
        )
        if (
          !u.bwapiUnit.isAttackFrame &&
          (now.isEmpty && u.bwapiUnit.getOrderTarget != foe.bwapiUnit || u.bwapiUnit.isIdle)
        ) u.bwapiUnit.attack(foe.bwapiUnit)
      }
  }

  private class Go(to: Pixel, close: Int = 64) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit =
      if (
        u.pixelDistanceCenter(to) > close &&
        (u.bwapiUnit.getOrder != bwapi.Order.Move || u.bwapiUnit.getTargetPosition.getDistance(to.bwapi) > 48)
      ) u.bwapiUnit.move(to.bwapi)
  }
}
