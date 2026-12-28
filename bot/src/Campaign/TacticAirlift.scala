package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import Micro.Actions.Action
import Micro.Agency.Commander
import ProxyBwapi.Races.Protoss
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Tactics.Tactic

import scala.collection.mutable

/** Carry these units along this route, which starts at the loading place and ends at the landing place.
  *
  * With decoys, one Shuttle carries everybody and that many others fly ahead of it, full of guards, to draw fire and
  * hold the place.
  *
  * @param zone     where people must be set down, if not simply at the end of the route
  * @param guards   who fills the decoys
  * @param gather   there all Shuttles wait for each other, and pass what shoots after it side by side
  * @param ashore   those already set down, who attack whatever stands at the first place of "prey" that is not yet seen
  *                 empty
  * @param park     between two flights the Shuttles wait there
  * @param rush     whoever is ashore strikes the target and nothing else
  * @param last     frames by which the Shuttle with the passengers goes on after the others
  * @param trip     which flight this is: a new number starts afresh
  * @param vanguard flyers that go ahead of everybody
  * @param hasty    Shuttles that are not full leave all the same after a while
  * @param casters  who stay behind and make false Shuttles, "fakes" of them
  * @param crew     the only Shuttles to use, if not all of them
  */
case class Airlift(
    passengers: Seq[FriendlyUnitInfo],
    route: Vector[Pixel],
    decoys: Int = 0,
    zone: Option[TileRectangle] = None,
    guards: Seq[FriendlyUnitInfo] = Seq.empty,
    gather: Option[Tile] = None,
    ashore: Seq[FriendlyUnitInfo] = Seq.empty,
    park: Option[Pixel] = None,
    rush: Boolean = false,
    led: Boolean = false,
    witness: Set[FriendlyUnitInfo] = Set.empty,
    screen: Int = 0,
    hunt: Option[bwapi.UnitType] = None,
    prey: Seq[Tile] = Seq.empty,
    last: Int = 16,
    trip: Int = 0,
    vanguard: Seq[FriendlyUnitInfo] = Seq.empty,
    hasty: Boolean = false,
    casters: Seq[FriendlyUnitInfo] = Seq.empty,
    fakes: Int = 4,
    crew: Option[Set[FriendlyUnitInfo]] = None
)

/** Carries out the blackboard airlift with every Shuttle we have. Its units are kept out of squads by
  * MissionPlanner.keepOut.
  */
class TacticAirlift extends Tactic {
  private def lift: Option[Airlift] = With.blackboard.airlift()

  private def shuttles: Vector[FriendlyUnitInfo] = With.units.ours
    .filter(unit => Campaign.carries(unit) && unit.complete && lift.flatMap(_.crew).forall(_.contains(unit)))
    .toVector

  override def units: Seq[FriendlyUnitInfo] = lift
    .map(now => now.passengers ++ now.casters ++ now.guards ++ now.ashore ++ now.vanguard ++ shuttles)
    .getOrElse(Seq.empty)

  /** Shuttles that are full, and on the way until empty. */
  private val flying = new mutable.HashSet[FriendlyUnitInfo]

  /** Which Shuttle each passenger is to board. */
  private val seats = new mutable.HashMap[FriendlyUnitInfo, FriendlyUnitInfo]

  private var logged = 0

  /** Which escorting Shuttle each guard is to board. */
  private val berths = new mutable.HashMap[FriendlyUnitInfo, FriendlyUnitInfo]

  /** With decoys, the one Shuttle that carries the passengers. */
  private var carrier: Option[FriendlyUnitInfo] = None
  private var departed                          = false

  private var struckAt    = 0
  private var trip        = 0
  private var aboardSince = 0

  /** When all Shuttles had come to the place where they gather. */
  private var assembled = -1
  private var comeAt    = 0

  /** When each Shuttle last set somebody down. */
  private val unloaded = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** The nearest point of the route. */
  private def along(airlift: Airlift, shuttle: FriendlyUnitInfo): Int =
    airlift.route.indices.minBy(i => shuttle.pixelDistanceCenter(airlift.route(i)))

  /** Where a Shuttle on its way out should fly next, while all of them are to pass together. The one with the
    * passengers goes "last" frames after the others.
    */
  private def together(airlift: Airlift, shuttle: FriendlyUnitInfo): Option[Pixel] =
    airlift.gather.filter(_ => departed).flatMap(place => {
      val stop = airlift.route.indices.minBy(i => airlift.route(i).pixelDistance(place.center))
      val meet = airlift.route(stop)
      val all  = shuttles.filter(_.loadedUnits.nonEmpty) ++ airlift.vanguard
      // One that was hurt or came late must not keep the others there for ever
      val come = all.count(_.pixelDistanceCenter(meet) < 32 * 4)
      if (come < all.size * 2 / 3) comeAt = With.frame
      if (
        assembled < 0 && all.nonEmpty &&
        (all.forall(_.pixelDistanceCenter(meet) < 32 * 3) ||
          airlift.hasty && With.framesSince(comeAt) > 24 * 12)
      ) {
        assembled = With.frame
        With.logger.debug(f"CAMPAIGN ${all.size} Shuttles go on together from ${meet.tile}")
      }
      // With false ones to go first, every real one stays behind them
      val masked  = shuttles.exists(fake) && !fake(shuttle)
      val wait    = if (masked) 2 * airlift.last else airlift.last
      val holding =
        airlift.screen > 0 && !screens(shuttle) && With.framesSince(assembled) < 24 ||
          bears(airlift, shuttle) && With.framesSince(assembled) < behind(airlift) ||
          !bears(airlift, shuttle) &&
          (carrier.contains(shuttle) || masked) && With.framesSince(assembled) < wait
      if (assembled < 0 || holding)
        Some(airlift.route(Math.min(stop, step(along(airlift, shuttle), airlift.route.size - 1))))
      else None
    })

  private def space(units: Iterable[FriendlyUnitInfo]): Int =
    units.toVector.map(_.unitClass.spaceRequired).sum

  override def launch(): Unit = lift.foreach(airlift => {
    if (With.framesSince(logged) >= 72) shuttles.foreach(shuttle => {
      logged = With.frame
      logState(shuttle)
    })

    if (airlift.trip != trip) {
      trip = airlift.trip
      departed = false
      assembled = -1
      berths.clear()
      seats.clear()
      spots.clear()
      unloaded.clear()
      screens.clear()
      carrier = None
    }
    val waiting = airlift.passengers.filterNot(_.loaded)
    val casting = airlift.decoys > 0 && !departed && shuttles.count(fake) < airlift.fakes
    // Nobody picks up the caster before the spells are cast
    val conjurer = if (casting) waiting.find(conjures) else None
    // These stay behind. They wait until everybody is aboard, as what they make lasts less than a minute
    val conjuring = if (casting) airlift.casters.filter(conjures) else Seq.empty
    seats --= conjurer
    seats --=
      seats.keys
        .filterNot(passenger => passenger.alive && waiting.contains(passenger) && seats(passenger).alive)
        .toVector
    flying --= flying.filterNot(shuttle => shuttle.alive && shuttle.loadedUnits.nonEmpty).toVector
    airlift.crew.foreach(crew =>
      With.units.ours
        .filter(unit => Campaign.carries(unit) && unit.complete && !crew.contains(unit))
        .foreach(_.intend(this).setAction(new Park(airlift.route.last)))
    )
    // Between two flights they wait at "park": left to themselves they pick somebody up and wander off
    airlift.park match {
      case Some(place) => shuttles.foreach(_.intend(this).setAction(new Park(place)))
      case None        => fly(airlift, waiting, conjurer, conjuring)
    }
    if (With.self.isZerg && (airlift.witness.nonEmpty || airlift.led)) board(airlift)
    if (With.self.isZerg && airlift.witness.nonEmpty) direct(airlift)
    // They stay behind until all set out, and are then the first to be shot at
    airlift.vanguard.foreach(unit =>
      unit.intend(this)
        .setTerminus(airlift.route.head)
        .setAction(if (departed) new Lure(airlift) else new Board(airlift, None))
    )
    strikeAshore(airlift)
    conjurer.foreach(caster =>
      carrier.foreach(shuttle =>
        caster.intend(this).setTerminus(airlift.route.head).setAction(new Conjure(shuttle))
      )
    )
    waiting.filterNot(conjurer.contains).foreach(passenger =>
      passenger.intend(this)
        .setTerminus(airlift.route.head)
        .setAction(new Board(airlift, seats.get(passenger)))
    )
  })

  /** Chooses the Shuttle that carries the passengers, fills the others, and gives every Shuttle its flight. */
  private def fly(
      airlift: Airlift,
      waiting: Seq[FriendlyUnitInfo],
      conjurer: Option[FriendlyUnitInfo],
      conjuring: Seq[FriendlyUnitInfo]
  ): Unit = {
    if (airlift.decoys > 0 && !carrier.exists(_.alive)) {
      carrier = Maff.minBy(shuttles.filterNot(fake))(shuttle =>
        (
          !shuttle.loadedUnits.exists(airlift.passengers.contains(_)),
          shuttle.loadedUnits.size,
          shuttle.pixelDistanceCenter(airlift.route.head).toInt / 320,
          shuttle.id
        )
      )
      // Those already on the way with full Shuttles go on without the one that was lost
      departed &&= airlift.gather.isDefined && shuttles.exists(shuttle =>
        shuttle.loadedUnits.nonEmpty && shuttle.pixelDistanceCenter(airlift.route.head) > 32 * 12
      )
    }
    if (airlift.decoys > 0) sendEscorts(airlift, waiting, conjuring)

    (if (airlift.decoys > 0) carrier.toVector else shuttles).foreach(shuttle => {
      val home = shuttle.pixelDistanceCenter(airlift.route.head) < 32 * 12

      def used = shuttle.loadedUnits.map(_.unitClass.spaceRequired).sum +
        seats.toVector.filter(_._2 == shuttle).map(_._1.unitClass.spaceRequired).sum

      if (!flying(shuttle) && home) waiting
        .filterNot(passenger => seats.contains(passenger) || conjurer.contains(passenger))
        .sortBy(_.pixelDistanceCenter(shuttle))
        .foreach(passenger =>
          if (used + passenger.unitClass.spaceRequired <= shuttle.unitClass.spaceProvided)
            seats(passenger) = shuttle
        )
      if (
        shuttle.loadedUnits.nonEmpty
        && !seats.values.exists(_ == shuttle)
        && (airlift.decoys == 0 || waiting.isEmpty || airlift.hasty && departed)
      ) flying += shuttle
      shuttle.intend(this).setAction(new Fly(airlift, flying(shuttle)))
    })
  }

  /** Those already set down go for the first target that still stands. */
  private def strikeAshore(airlift: Airlift): Unit = {
    def stands(target: Tile, tiles: Int): Boolean =
      preyAt(target, tiles).exists(enemy => airlift.prey.size == 1 || enemy.unitClass.isBuilding)

    if (airlift.ashore.nonEmpty && With.framesSince(struckAt) >= 48) {
      struckAt = With.frame
      logAshore(airlift)
    }
    airlift.prey
      .find(target => !target.visible || stands(target, 2))
      .orElse(airlift.prey.lastOption)
      .foreach(target =>
        airlift.ashore.foreach(unit =>
          unit.intend(this)
            .setTerminus(target.center)
            .setAction(
              if (airlift.hunt.isDefined && game(airlift).nonEmpty) new Hunt(airlift)
              else if (airlift.led) new Led
              else new Strike(target, airlift.rush, airlift.witness)
            )
        )
      )
  }

  private def logAshore(airlift: Airlift): Unit = {
    val who = airlift.ashore
      .groupBy(_.unitClass.toString)
      .map { case (name, units) => f"$name ${units.size}" }
      .mkString(", ")
    val targets = airlift.prey
      .map(target => {
        val nearest = Maff.minBy(
          preyAt(target, 3).filter(enemy => airlift.prey.size == 1 || enemy.unitClass.isBuilding)
        )(_.pixelDistanceCenter(target.center))
        target.toString + " " +
          nearest
            .map(enemy => f"${enemy.unitClass} ${enemy.hitPoints}+${enemy.shieldPoints}")
            .getOrElse(if (target.visible) "nothing" else "unseen")
      })
      .mkString(", ")
    val foes = With.units.enemy
      .filter(enemy => enemy.visible && airlift.ashore.exists(_.pixelDistanceCenter(enemy) < 32 * 8))
      .groupBy(_.unitClass.toString)
      .map { case (name, units) => f"$name ${units.size}" }
      .mkString(", ")
    val dead = With.units.deadEnemy.count(_.unitClass.bwapiType == bwapi.UnitType.Terran_Civilian)
    With.logger.debug(
      "CAMPAIGN ashore: " + (if (dead > 0) f"$dead scientists dead; " else "") + who + "; targets " +
        targets +
        "; foes " + foes
    )
  }

  private def logState(shuttle: FriendlyUnitInfo): Unit = {
    val foes = With.units.enemy
      .filter(enemy => enemy.visible && enemy.pixelDistanceCenter(shuttle) < 32 * 10)
      .map(enemy => enemy.unitClass + " " + enemy.tile)
      .take(5)
      .mkString(", ")
    val coming = seats
      .filter(_._2 == shuttle)
      .keys
      .map(unit => f"${unit.unitClass} ${unit.tile} ${unit.order} ready ${unit.ready}")
      .mkString("; ")
    With.logger.debug(
      f"CAMPAIGN shuttle ${shuttle.tile} ${shuttle.order} " +
        f"health ${shuttle.hitPoints}+${shuttle.shieldPoints} " +
        f"told ${With.framesSince(sentAt.getOrElse(shuttle, With.frame))} " +
        f"last ${shuttle.bwapiUnit.getLastCommand.getType} ${With.frame -
            shuttle.bwapiUnit.getLastCommandFrame} " +
        f"foes $foes " +
        f"carries ${shuttle.loadedUnits.size} flying ${flying(shuttle)} seats $coming"
    )
  }

  /** Fills the Shuttles that fly ahead with guards, and sends them off once everyone is aboard. */
  private def sendEscorts(
      airlift: Airlift,
      waiting: Seq[FriendlyUnitInfo],
      conjuring: Seq[FriendlyUnitInfo]
  ): Unit = {
    val ahead = shuttles.filterNot(carrier.contains).sortBy(_.id)
    val here  = airlift.guards.filterNot(_.loaded)
    berths --=
      berths.keys
        .filterNot(guard => guard.alive && here.contains(guard) && berths(guard).alive)
        .toVector

    def taken(shuttle: FriendlyUnitInfo): Int =
      space(shuttle.loadedUnits) + space(berths.filter(_._2 == shuttle).keys)

    // Spread over all Shuttles: over the guns each has time to set down one or two
    if (!departed) here
      .filterNot(berths.contains)
      .sortBy(guard => (!airlift.witness.contains(guard), guard.pixelDistanceCenter(airlift.route.head)))
      .foreach(guard =>
        Maff.minBy(ahead.filter(shuttle =>
          !fake(shuttle)
            && taken(shuttle) + guard.unitClass.spaceRequired <= shuttle.unitClass.spaceProvided
        ))(shuttle => (taken(shuttle), shuttle.id)).foreach(berths(guard) = _)
      )
    // They leave once everyone is aboard, and need not come back. A guard who cannot come aboard must not keep the
    // others for ever
    if (waiting.nonEmpty || departed) aboardSince = With.frame
    // Ten seconds are too few for a full load of ground troops who stand all over the base
    val patient =
      if (airlift.crew.isDefined && here.isEmpty) false
      else if (airlift.hasty)
        With.framesSince(aboardSince) < 24 * (if (airlift.led) 45 else if (With.self.isTerran) 40 else 10)
      else airlift.gather.isEmpty || With.framesSince(aboardSince) < 24 * 60
    if (!departed && airlift.hasty && With.frame % 72 < 2) With.logger.debug(
      f"CAMPAIGN loading: ${waiting.size} passengers and ${here.size} guards on the ground, " +
        f"${conjuring.size} still to conjure, ${ahead.count(fake)} false Shuttles, " +
        f"${With.framesSince(aboardSince)} frames since all were in"
    )
    val ready = ahead.count(shuttle =>
      fake(shuttle) || (
        if (patient) space(shuttle.loadedUnits) >= shuttle.unitClass.spaceProvided
        else shuttle.loadedUnits.nonEmpty
      )
    )
    val needed = if (airlift.hasty && !patient) 0 else airlift.decoys
    if (!departed && waiting.isEmpty && conjuring.isEmpty && ready >= needed) {
      departed = true
      assembled = -1
      screens ++= shuttles.filter(shuttle =>
        shuttle.loadedUnits.isEmpty && !carrier.contains(shuttle) &&
          shuttle.pixelDistanceCenter(airlift.route.head) < 32 * 20
      ).take(airlift.screen)
      With.logger.debug(
        f"CAMPAIGN airlift sets out: ${ahead.size} escorts, ${ahead.count(fake)} of them false"
      )
    }
    if (!patient && !departed) conjuring.foreach(caster =>
      carrier.foreach(shuttle =>
        caster.intend(this).setTerminus(airlift.route.head).setAction(new Conjure(shuttle))
      )
    )
    ahead.foreach(shuttle =>
      shuttle.intend(this).setAction(
        if (departed && (fake(shuttle) || shuttle.loadedUnits.nonEmpty)) new Lure(airlift)
        else new Load(airlift, berths.filter(_._2 == shuttle).keys.toVector)
      )
    )
    if (!departed) here.foreach(guard =>
      guard.intend(this)
        .setTerminus(airlift.route.head)
        .setAction(new Board(airlift, berths.get(guard)))
    )
  }

  // False Shuttles draw as much fire as real ones and cost only energy. Heroes know the spell without research.

  private var casts  = 0
  private var castAt = -1000

  private def fake(shuttle: FriendlyUnitInfo): Boolean = shuttle.bwapiUnit.isHallucination

  private def conjures(unit: FriendlyUnitInfo): Boolean = (
    unit.energy >= 100
      && casts < (if (lift.exists(_.casters.nonEmpty)) 60 else 12)
      && (unit.unitClass.isHero || With.self.hasTech(Protoss.Hallucination))
      && unit.bwapiUnit.getType.abilities.contains(bwapi.TechType.Hallucination)
  )

  /** The caster makes false copies of the Shuttle. */
  private class Conjure(shuttle: FriendlyUnitInfo) extends Action {
    override protected def perform(caster: FriendlyUnitInfo): Unit = {
      lazy val pause = if (lift.exists(_.casters.nonEmpty)) 12 else 48
      if (!conjures(caster)) {
        // An order outlives the moment it was given for
      } else if (caster.pixelDistanceCenter(shuttle) > 32 * 6) {
        caster.agent.decision.set(shuttle.pixel)
        Commander.move(caster)
      } else if (With.framesSince(castAt) > pause) {
        val sent = caster.bwapiUnit.useTech(bwapi.TechType.Hallucination, shuttle.bwapiUnit)
        castAt = With.frame
        if (sent) casts += 1
        With.logger.debug(
          f"CAMPAIGN hallucination on ${shuttle.tile}: accepted $sent, energy ${caster.energy}, " +
            f"Shuttles ${shuttles.size}"
        )
      }
    }
  }

  /** Orders given here and now, not by each unit's own turn to think: with a large army those turns come hundreds of
    * frames apart, and full Overlords would hang in the enemy's fire.
    */
  private def board(l: Airlift): Unit = {
    val head = l.route.head
    // Those who load get such orders too, or passengers and Overlords would wait for each other for minutes
    shuttles.filter(s =>
      !screens(s) && (s.loadedUnits.isEmpty || !departed) && s.pixelDistanceCenter(head) > 32 * 5
    ).foreach(s => { s.agent.decision.set(homeward(l, s)); go(s) })
    if (!departed) (berths.toVector ++ seats.toVector).filter(b =>
      !b._1.loaded && b._1.alive && b._2.alive && With.framesSince(sentAt.getOrElse(b._1, -1000)) >= 36
    ).foreach { case (g, s) =>
      sentAt(g) = With.frame
      if (s.pixelDistanceCenter(head) < 32 * 8) {
        if (!Option(g.bwapiUnit.getOrderTarget).contains(s.bwapiUnit)) g.bwapiUnit.rightClick(s.bwapiUnit)
      } else if (g.pixelDistanceCenter(head) > 32 * 5) g.bwapiUnit.move(head.bwapi)
    }
  }

  private def direct(l: Airlift): Unit = {
    if (departed) screens.filter(_.alive).foreach(s => {
      s.agent.decision.set(together(l, s).getOrElse(if (along(l, s) >= l.route.size - 12) l.prey.head.center
      else l.route(step(along(l, s), l.route.size - 1))))
      go(s)
    })
    if (departed) shuttles.filter(_.loadedUnits.nonEmpty).foreach(s =>
      if (landed(l, s)) unload(l, s)
      else { s.agent.decision.set(together(l, s).getOrElse(onward(l, s))); go(s) }
    )
    val at = l.prey.find(t => !t.visible || preyAt(t, 2).nonEmpty).orElse(l.prey.lastOption)
    if (l.rush) at.foreach(t => {
      val target = Maff.minBy(preyAt(t, 3).filter(_.unitClass.isBuilding))(_.pixelDistanceCenter(t.center))
      val here   = l.ashore.filter(u => !u.loaded && !u.flying && u.pixelDistanceCenter(t.center) < 32 * 20)
      val there  = here.filter(l.witness.contains)
      val spared = target.exists(_.hitPoints < 600) && there.nonEmpty && !there.exists(beside(_, t))
      val others = if (spared) With.units.enemy.filter(e =>
        e.visible && !target.contains(e) && e.pixelDistanceCenter(t.center) < 32 * 14
      ).toVector
      else Vector.empty
      here.filter(u => With.framesSince(sentAt.getOrElse(u, -1000)) >= 24).foreach(u => {
        def attack(e: ProxyBwapi.UnitInfo.UnitInfo): Unit =
          if (!Option(u.bwapiUnit.getOrderTarget).contains(e.bwapiUnit)) u.bwapiUnit.attack(e.bwapiUnit)
        sentAt(u) = With.frame
        if (l.witness.contains(u) && With.framesSince(spokeAt) >= 24) {
          spokeAt = With.frame
          With.logger.debug(
            f"CAMPAIGN witnesses ${there.map(w => w.tile + " " + w.hitPoints + "+" + w.shieldPoints).mkString(", ")}, beside it ${there.count(beside(_, t))}, spared $spared"
          )
        }
        if (l.witness.contains(u)) {
          if (beside(u, t)) {
            if (target.isDefined && u.pixelDistanceEdge(target.get) < 40) attack(target.get)
            else u.bwapiUnit.holdPosition()
          } else if (target.exists(_.hitPoints <= 1500)) u.bwapiUnit.move(t.center.bwapi)
        } else if (spared) Maff.minBy(others.filter(u.canAttack(_)))(_.pixelDistanceCenter(u)).foreach(attack)
        else if (target.isDefined) attack(target.get)
        else u.bwapiUnit.move(t.center.bwapi)
      })
    })
  }

  private def preyAt(target: Tile, tiles: Int): Iterable[UnitInfo] = With.units.enemy.filter(enemy =>
    enemy.visible && !enemy.flying && enemy.pixelDistanceCenter(target.center) < 32 * tiles
  )

  /** The bot's own fighters may know of no way across a small ledge, and stand still. */
  private def hidden: Boolean = !With.self.isZerg || lift.exists(_.ashore.exists(_.cloaked))

  /** Each goes for the one nearest to him, six to one at most: sent for one after another, they would run past the
    * rest.
    */
  private val chasing = new mutable.HashMap[FriendlyUnitInfo, ProxyBwapi.UnitInfo.UnitInfo]
  private def game(l: Airlift): Vector[ProxyBwapi.UnitInfo.UnitInfo] = With.units.enemy.filter(e =>
    e.alive && l.hunt.contains(e.unitClass.bwapiType) && e.likelyStillThere
  ).toVector

  private class Hunt(l: Airlift) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = {
      val left = game(l)
      chasing --= chasing.keys.filterNot(_.alive).toVector
      if (!chasing.get(u).exists(left.contains)) {
        chasing -= u
        Maff.minBy(
          left
        )(e => u.pixelDistanceCenter(e) + 320 * (chasing.values.count(_ == e) / 6)).foreach(chasing(u) = _)
      }
      // The next one far off, and somebody with a gun close by: him first
      val armed = if (chasing.get(u).exists(_.pixelDistanceCenter(u) < 32 * 7)) None
      else Maff.minBy(With.units.enemy.filter(e =>
        e.visible && !e.flying && !e.unitClass.isBuilding && e.unitClass.attacksGround && u.canAttack(e) &&
          e.pixelDistanceCenter(u) < 32 * 5
      ))(_.pixelDistanceCenter(u))
      if (armed.isDefined) {
        if (!Option(u.bwapiUnit.getOrderTarget).exists(_.getType.canAttack))
          u.bwapiUnit.attack(armed.get.bwapiUnit)
      } else chasing.get(u).foreach(e =>
        if (e.visible) { if (u.bwapiUnit.getOrderTarget != e.bwapiUnit) u.bwapiUnit.attack(e.bwapiUnit) }
        else { u.agent.decision.set(e.pixel); Commander.move(u) }
      )
    }
  }

  /** Whether this one stands beside the target. With "rush" and someone who must stand there when it falls, he goes
    * there first, and the others leave it its last 600 health until he does: the Overmind comes back to life if it
    * falls without him.
    */
  private def beside(u: FriendlyUnitInfo, at: Tile): Boolean = Math.abs(u.x - at.center.x) < 32 * 4 + 8 &&
    Math.abs(u.y - at.center.y) < 32 * 3 + 8

  /** Empty Overlords that fly a second ahead of the full ones and hover over the target, to be shot at in their place.
    */
  private val screens                                         = new mutable.HashSet[FriendlyUnitInfo]
  private var spokeAt                                         = 0
  private def bears(l: Airlift, s: FriendlyUnitInfo): Boolean = s.loadedUnits.exists(l.witness.contains)

  /** How many frames to wait: who must stand by the target lands beside it, the later the more health it has. Too late,
    * and the others hold their fire for want of him.
    */
  private def behind(l: Airlift): Int = l.prey.headOption.flatMap(t =>
    Maff.minBy(With.units.enemy.filter(e =>
      e.alive && e.unitClass.isBuilding && e.pixelDistanceCenter(t.center) < 64
    ))(_.pixelDistanceCenter(t.center))
  ).map(e => Maff.clamp((e.hitPoints - 500) / 25, 0, 80)).getOrElse(80)

  /** Dropping gives them their orders. */
  private class Led extends Action { override protected def perform(u: FriendlyUnitInfo): Unit = {} }
  private class Strike(at: Tile, rush: Boolean, witness: Set[FriendlyUnitInfo]) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = if (!With.self.isZerg || witness.isEmpty) {
      val alive = witness.filter(w => w.alive && !w.loaded && w.pixelDistanceCenter(at.center) < 32 * 20)
      val early = preyAt(at, 3).exists(_.hitPoints > 1500)
      if (rush && alive.nonEmpty && With.framesSince(spokeAt) >= 24) {
        spokeAt = With.frame
        With.logger.debug(
          f"CAMPAIGN witnesses at ${alive.map(w => w.tile + " " + w.hitPoints + "+" + w.shieldPoints).mkString(", ")}, beside it ${alive.count(beside(_, at))}"
        )
      }
      val spared = rush && alive.nonEmpty && !alive.exists(beside(_, at)) &&
        preyAt(at, 3).exists(_.hitPoints < 600)
      if (rush && alive.contains(u) && early) {
        if (With.framesSince(sentAt.getOrElse(u, -1000)) >= 48) {
          sentAt(u) = With.frame
          u.bwapiUnit.holdPosition()
        }
      } else if (rush && alive.contains(u) && !beside(u, at)) {
        u.agent.decision.set(at.center)
        if (With.framesSince(sentAt.getOrElse(u, -1000)) >= 12 && u.bwapiUnit.move(at.center.bwapi))
          sentAt(u) = With.frame
      } else if (spared && !alive.contains(u)) Maff.minBy(With.units.enemy.filter(e =>
        e.visible && u.canAttack(e) && u.pixelDistanceCenter(e) < 32 * 12 && !preyAt(at, 3).exists(_ == e)
      ))(e => (!e.unitClass.attacksGround, u.pixelDistanceCenter(e))).foreach(e => {
        u.agent.toAttack = Some(e)
        Commander.attack(u)
      })
      else strike(u)
    }
    private def strike(unit: FriendlyUnitInfo): Unit = {
      // Those who can be seen anyway keep the enemy off the others: first what sees the cloaked, then what shoots
      def guards =
        if (rush || unit.cloaked || unit.unitClass.isWorker) Iterable.empty[UnitInfo]
        else With.units.enemy.filter(enemy =>
          enemy.visible
            && unit.canAttack(enemy)
            && unit.pixelDistanceCenter(enemy) < 32 * 9
            && (enemy.unitClass.isDetector && hidden ||
              enemy.unitClass.attacksGround && !enemy.unitClass.isWorker)
        )

      def prey = preyAt(at, 5).filter(_ => !unit.unitClass.isWorker)

      Maff.minBy(guards)(enemy => (!(enemy.unitClass.isDetector && hidden), unit.pixelDistanceCenter(enemy)))
        .orElse(Maff.minBy(prey)(_.pixelDistanceCenter(at.center))) match {
        case Some(enemy) =>
          unit.agent.toAttack = Some(enemy)
          Commander.attack(unit)
        case None =>
          unit.agent.decision.set(at.center)
          Commander.move(unit)
      }
    }
  }

  /** A Shuttle with passengers flies out and sets them down, or comes home and picks up those who have a seat in it. */
  private class Fly(airlift: Airlift, outward: Boolean) extends Action {
    override protected def perform(shuttle: FriendlyUnitInfo): Unit = {
      val route = if (outward) airlift.route else airlift.route.reverse
      if (
        landed(airlift, shuttle)
        && (outward || shuttle.loadedUnits.nonEmpty && airlift.zone.isDefined)
      ) {
        unload(airlift, shuttle)
      } else if (!outward && shuttle.pixelDistanceCenter(route.last) < 32 * 4) {
        Maff.minBy(seats.filter(_._2 == shuttle).keys)(_.pixelDistanceCenter(shuttle))
          .foreach(Commander.rightClick(shuttle, _))
      } else {
        // Head a few steps past the nearest point of the route
        val at = route.indices.minBy(i => shuttle.pixelDistanceCenter(route(i)))
        // Stay behind the decoys while there are any, so that they are shot at first
        val leaders =
          if (airlift.decoys == 0) Vector.empty
          else shuttles
            .filterNot(other =>
              carrier.contains(other) || airlift.hasty && !fake(other) && other.loadedUnits.isEmpty
            )
            .map(along(airlift, _))
        val wait = outward && airlift.decoys > 0 && (
          !departed || (
            leaders.nonEmpty
              && leaders.max < route.size - 4
              && leaders.max < at + (if (shuttles.exists(fake)) 3 else 9)
          )
        )
        val held = wait && airlift.gather.isEmpty || outward && airlift.decoys > 0 && !departed
        shuttle.agent.decision.set(
          together(airlift, shuttle)
            .filter(_ => outward)
            .getOrElse(
              if (outward && departed && airlift.witness.nonEmpty) onward(airlift, shuttle)
              else route(if (held) at else step(at, route.size - 1))
            )
        )
        go(shuttle)
      }
    }
  }

  private val sentAt = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** Orders for all of them on one frame and to the same places: the game then takes them as a few orders for groups.
    * Of orders given one by one to two dozen Overlords most are lost, and they hang in the air under fire.
    */
  private def go(s: FriendlyUnitInfo): Unit = if (!With.self.isZerg) Commander.move(s)
  else if (
    With.framesSince(sentAt.getOrElse(s, -1000)) >= 24 ||
    With.framesSince(sentAt.getOrElse(s, -1000)) >= 8 && s.velocity.lengthSquared < 0.25
  ) {
    if (sentAt.isEmpty) With.game.setCommandOptimizationLevel(2)
    sentAt(s) = With.frame
    s.bwapiUnit.move(s.agent.decision().bwapi)
  }

  /** Zerg: the same few places for all, so that their orders are alike. */
  private def step(i: Int, last: Int): Int =
    if (With.self.isZerg) Math.min(last, (i + 14) / 6 * 6) else Math.min(last, i + 4)

  /** With "beside" each has a place of its own in the zone. On the same few tiles they would wait for each other under
    * fire.
    */
  private val spots = new mutable.HashMap[FriendlyUnitInfo, Pixel]
  private def spot(l: Airlift, s: FriendlyUnitInfo): Option[Pixel] =
    if (l.witness.isEmpty || l.zone.isEmpty || l.prey.isEmpty) None
    else {
      if (!spots.contains(s)) {
        val z     = l.zone.get
        val built = With.units.enemy.filter(e =>
          e.unitClass.isBuilding && !e.flying && z.expand(3, 3).contains(e.tile)
        ).toVector
        val free = (for (
          x <- z.startInclusive.x to z.endExclusive.x by 2; y <- z.startInclusive.y to z.endExclusive.y by 2
        ) yield Tile(x, y)).filter(t =>
          t.valid && t.walkable
            && !built.exists(b =>
              Math.abs(b.x - t.center.x) < 16 * b.unitClass.tileWidth + 20 &&
                Math.abs(b.y - t.center.y) < 16 * b.unitClass.tileHeight + 20
            ) && !spots.values.exists(_.tile == t)
        )
        val kept = if (bears(l, s)) 0 else shuttles.count(o => o != s && bears(l, o) && !spots.contains(o))
        free.sortBy(_.center.pixelDistance(l.prey.head.center)).drop(kept).headOption.foreach(t =>
          spots(s) = t.center
        )
        With.logger.debug(
          f"CAMPAIGN place to land for one at ${s.tile}: ${spots.get(s).map(_.tile)}, ${free.size} free"
        )
      }
      spots.get(s)
    }

  /** From fifteen steps before the end each flies straight to his own place. Told only at the end, they would cross the
    * zone once more under fire.
    */
  private def onward(l: Airlift, s: FriendlyUnitInfo): Pixel = {
    val at = along(l, s)
    (if (at >= l.route.size - 15) spot(l, s) else None).getOrElse(l.route(step(at, l.route.size - 1)))
  }

  private def landed(l: Airlift, s: FriendlyUnitInfo): Boolean = if (l.witness.nonEmpty && spots.contains(s))
    s.pixelDistanceCenter(spots(s)) < 40 ||
    l.zone.exists(_.contains(s.tile)) && (s.hitPoints < 130 || unloaded.contains(s))
  else l.zone.map(z => z.contains(s.tile) && s.tile.walkable).getOrElse(s.pixelDistanceCenter(l.route.last) <
    32 * 3)

  private val aboard = new mutable.HashMap[FriendlyUnitInfo, (Int, Int)]

  private def unload(airlift: Airlift, shuttle: FriendlyUnitInfo): Unit = {
    val inside = airlift.zone.exists(zone => zone.contains(shuttle.tile)) && shuttle.tile.walkable
    if (!aboard.get(shuttle).exists(_._1 == shuttle.loadedUnits.size))
      aboard(shuttle) = (shuttle.loadedUnits.size, With.frame)
    val stuck = With.framesSince(aboard(shuttle)._2)

    // Over a cliff or a crowd nobody can get out: make for the most open ground there, and try again
    def openness(tile: Tile): Int =
      (for (x <- -2 to 2; y <- -2 to 2) yield tile.add(x, y)).count(near => near.valid && near.walkable)
    lazy val open = airlift.zone.flatMap(zone =>
      Maff.minBy(zone.tiles.filter(_.walkable))(tile =>
        (-openness(tile), tile.center.pixelDistance(shuttle.pixel))
      )
    )
    // An Overlord told to set down one after another takes a hundred frames for each: here one order for all, where it
    // is
    if (With.self.isZerg && inside && stuck < 90) {
      if (With.framesSince(unloaded.getOrElse(shuttle, -1000)) > 96) {
        unloaded(shuttle) = With.frame
        With.logger.debug(
          f"CAMPAIGN setting down ${shuttle.loadedUnits.size} at ${shuttle.tile}, order taken ${shuttle.bwapiUnit.unloadAll(shuttle.pixel.bwapi)}, health ${shuttle.hitPoints}"
        )
      }
    } else if (
      inside
      && stuck >= 20
      && stuck / 20 % 2 == 1
      && open.exists(_.center.pixelDistance(shuttle.pixel) > 24)
    ) {
      shuttle.agent.decision.set(open.get.center)
      Commander.move(shuttle)
    } else if (inside && shuttle.loadedUnits.nonEmpty) {
      // Setting people down one by one works on the move, and a refused order costs nothing. Heroes go first
      val sent = Maff.minBy(shuttle.loadedUnits)(passenger => (!passenger.unitClass.isHero, passenger.id))
        .exists(passenger => shuttle.bwapiUnit.unload(passenger.bwapiUnit))
      if (With.framesSince(unloaded.getOrElse(shuttle, -1000)) > 12) {
        unloaded(shuttle) = With.frame
        With.logger.debug(
          f"CAMPAIGN setting down ${shuttle.loadedUnits.size} at ${shuttle.tile}, order taken $sent, " +
            f"health ${shuttle.hitPoints}+${shuttle.shieldPoints}"
        )
      }
    } else if (With.framesSince(unloaded.getOrElse(shuttle, -1000)) > 72) {
      // Repeating this order starts the unloading afresh, so give it time
      unloaded(shuttle) = With.frame
      shuttle.bwapiUnit.unloadAll(airlift.route.last.bwapi)
    }
  }

  /** A Shuttle that has no part in this flight flies there, sets down whoever it carries, and waits. */
  private class Park(at: Pixel) extends Action {
    override protected def perform(shuttle: FriendlyUnitInfo): Unit =
      if (shuttle.loadedUnits.nonEmpty && shuttle.pixelDistanceCenter(at) < 32 * 4) {
        if (With.framesSince(unloaded.getOrElse(shuttle, -1000)) > 72) {
          unloaded(shuttle) = With.frame
          shuttle.bwapiUnit.unloadAll(at.bwapi)
        }
      } else {
        shuttle.agent.decision.set(at)
        Commander.move(shuttle)
      }
  }

  /** The way beyond the gathering place is for one passage only, and all together. */
  private def homeward(l: Airlift, s: FriendlyUnitInfo): Pixel = {
    val safe = l.gather.map(g => l.route.indices.minBy(i => l.route(i).pixelDistance(g.center))).getOrElse(
      l.route.size - 1
    )
    val at = Math.min(along(l, s), safe)
    l.route(if (s.pixelDistanceCenter(l.route(at)) > 32 * 6) at
    else Math.max(0, at - (if (With.self.isZerg) 10 else 4)))
  }

  /** A decoy that is not full waits at the start of the route and takes its guards aboard. */
  private class Load(airlift: Airlift, guards: Seq[FriendlyUnitInfo]) extends Action {
    override protected def perform(shuttle: FriendlyUnitInfo): Unit = {
      val start = airlift.route.head
      // Whoever climbed in while the Shuttle stood idle at home does not come along to fetch others
      if (!departed && shuttle.loadedUnits.nonEmpty && landed(airlift, shuttle) && airlift.zone.isDefined)
        unload(airlift, shuttle)
      else if (shuttle.pixelDistanceCenter(start) > 32 * 5) {
        shuttle.agent.decision.set(homeward(airlift, shuttle))
        Commander.move(shuttle)
      } else if (guards.isEmpty) {
        shuttle.agent.decision.set(start)
        Commander.move(shuttle)
      } else Maff.minBy(guards)(_.pixelDistanceCenter(shuttle)).foreach(Commander.rightClick(shuttle, _))
    }
  }

  /** A decoy flies the route, ahead of the one with the passengers. */
  private class Lure(airlift: Airlift) extends Action {
    override protected def perform(shuttle: FriendlyUnitInfo): Unit =
      if (landed(airlift, shuttle)) unload(airlift, shuttle)
      else {
        shuttle.agent.decision.set(together(airlift, shuttle).getOrElse(onward(airlift, shuttle)))
        go(shuttle)
      }
  }

  /** Go to the start of the route, and into the Shuttle once it is there. */
  private class Board(airlift: Airlift, shuttle: Option[FriendlyUnitInfo]) extends Action {
    override protected def perform(passenger: FriendlyUnitInfo): Unit =
      if (shuttle.exists(_.pixelDistanceCenter(airlift.route.head) < 32 * 5))
        Commander.rightClick(passenger, shuttle.get)
      else if (passenger.pixelDistanceCenter(airlift.route.head) > 32 * 5) {
        passenger.agent.decision.set(airlift.route.head)
        Commander.move(passenger)
      }
  }
}

/** Finds where to land and how to fly there without passing anything that shoots at the air. */
object AirRoute {

  /** @param guns   the enemy's anti-air: where, and its range in tiles
    * @param within where to land. Without it, anywhere out of range of every gun from which the goal can be walked to
    */
  def find(
      from: Pixel,
      goal: Pixel,
      guns: Seq[(Tile, Int)],
      within: Option[TileRectangle] = None
  ): Option[Vector[Pixel]] = {
    val width        = With.mapTileWidth
    val height       = With.mapTileHeight
    val danger       = dangerMap(guns, width, height)
    val (cost, back) = cheapestWays(from.tile, danger, width, height)

    val open = (0 until width * height)
      .filter(i => (within.isDefined || danger(i) == 0) && cost(i) < Double.MaxValue)
      .map(i => Tile(i % width, i / width))
      .filter(tile => within.forall(_.contains(tile)))
      .filter(tile => tile.adjacent9.forall(near => near.valid && near.walkable))
    val near = open.map(tile => (tile, tile.groundPixels(goal.walkableTile) / 32)).filter(_._2 < 1000)
    // On a small ledge the bot may know of no way from one tile to the next: whoever named the landing place knew
    // better
    val sites =
      if (near.isEmpty && within.isDefined) open.map(tile => (tile, tile.center.pixelDistance(goal) / 32))
      else near
    if (sites.isEmpty || near.isEmpty) With.logger.debug(
      f"CAMPAIGN airlift to ${goal.tile}: ${open.size} places to land, ${near.size} of them joined to the goal"
    )

    // On the edge of the wanted place a Shuttle drifts out of it between one passenger and the next, and stays longer
    // under fire
    def edges(tile: Tile): Int = within
      .map(zone =>
        Seq(
          tile.x == zone.startInclusive.x,
          tile.x == zone.endExclusive.x - 1,
          tile.y == zone.startInclusive.y,
          tile.y == zone.endExclusive.y - 1
        ).count(identity)
      )
      .getOrElse(0)

    Maff.minBy(sites) { case (tile, walk) => cost(tile.x + tile.y * width) + walk + 40 * edges(tile) }
      .map { case (site, walk) =>
        val path = new mutable.ArrayBuffer[Pixel]
        var i    = site.x + site.y * width
        while (i >= 0) {
          path += Tile(i % width, i / width).center
          i = back(i)
        }
        val passed = path.map(pixel => danger(pixel.tile.x + pixel.tile.y * width)).sum
        With.logger.debug(
          f"CAMPAIGN airlift from ${from.tile} to land at $site, ${path.size} tiles by air, " +
            f"$walk%.0f on foot to ${goal.tile}, danger passed $passed%.0f"
        )
        path.reverse.toVector
      }
  }

  /** How dangerous each tile is. Inside a gun's reach is far worse than near it: a tile of travel costs 100 there, 4 a
    * tile outside, 1 to 2 beyond.
    */
  private def dangerMap(guns: Seq[(Tile, Int)], width: Int, height: Int): Array[Double] = {
    val danger = new Array[Double](width * height)
    guns.foreach { case (gun, range) =>
      val reach = range + 3
      for (
        x <- Math.max(0, gun.x - reach) to Math.min(width - 1, gun.x + reach);
        y <- Math.max(0, gun.y - reach) to Math.min(height - 1, gun.y + reach)
      ) {
        val distance = Math.sqrt((x - gun.x) * (x - gun.x) + (y - gun.y) * (y - gun.y))
        // Reach is measured from edge to edge, so a gun two tiles wide hits a Shuttle whose middle is a tile and more
        // beyond its range
        val dx  = Math.max(0, Math.abs(x - gun.x) * 32 - 36)
        val dy  = Math.max(0, Math.abs(y - gun.y) * 32 - 32)
        val hit = dx * dx + dy * dy <= range * range * 32 * 32
        if (distance <= reach) danger(x + y * width) += (
          if (distance <= range + 0.7) 4.0
          else if (hit) 0.4
          else if (distance <= range + 2) 0.12
          else 0.04
        )
      }
    }
    danger
  }

  /** What it costs to fly to each tile, and the tile one comes from on the way there (-1 at the start). */
  private def cheapestWays(
      from: Tile,
      danger: Array[Double],
      width: Int,
      height: Int
  ): (Array[Double], Array[Int]) = {
    val cost  = Array.fill(width * height)(Double.MaxValue)
    val back  = Array.fill(width * height)(-1)
    val queue = mutable.PriorityQueue.empty[(Double, Int)](Ordering.by[(Double, Int), Double](-_._1))
    val start = from.x + from.y * width
    cost(start) = 0
    queue.enqueue((0.0, start))
    while (queue.nonEmpty) {
      val (sofar, i) = queue.dequeue()
      if (sofar <= cost(i)) for (dx <- -1 to 1; dy <- -1 to 1 if dx != 0 || dy != 0) {
        val x = i % width + dx
        val y = i / width + dy
        if (x >= 1 && y >= 1 && x < width - 1 && y < height - 1) {
          val j    = x + y * width
          val next = sofar + Math.sqrt(dx * dx + dy * dy) * (1 + 25 * danger(j))
          if (next < cost(j)) {
            cost(j) = next
            back(j) = i
            queue.enqueue((next, j))
          }
        }
      }
    }
    (cost, back)
  }
}
