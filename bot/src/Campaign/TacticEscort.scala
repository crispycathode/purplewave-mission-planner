package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile}
import Micro.Actions.{Action, Idle}
import Micro.Agency.Commander
import ProxyBwapi.Races.{Protoss, Zerg}
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Tactics.Tactic

import scala.collection.mutable

/** Take these units there. They avoid fights unless given a target, or keep walking along a route if given one that our
  * army has cleared. Set on the blackboard by a mission plan.
  *
  * @param target the one enemy they attack
  * @param going  whether they are on their way to the mission's place, and not just waiting
  * @param route  places to pass, if the straight way will not do
  */
case class Escort(
    units: Seq[FriendlyUnitInfo],
    to: Pixel,
    target: Option[UnitInfo] = None,
    going: Boolean = false,
    route: Vector[Tile] = Vector.empty,
    attack: Boolean = false
)

/** Carries out blackboard escorts. The units are kept out of every other squad by MissionPlanner.keepOut. */
class TacticEscort extends Tactic {

  /** How far along its route each unit has come. */
  private val reached = new mutable.HashMap[FriendlyUnitInfo, Int]
  private var told    = -1000

  /** The next place on the way. It only counts up, so nobody turns back. */
  private def next(unit: FriendlyUnitInfo, route: Vector[Tile]): Pixel = {
    var place = Math.min(
      route.size - 1,
      reached.getOrElse(unit, route.indices.minBy(i => unit.pixelDistanceCenter(route(i).center)))
    )
    while (
      place < route.size - 1 &&
      (if (Jumps.waits(route(place).center, route(place + 1).center))
         Jumps.passed(unit.pixel, route(place).center, route(place + 1).center)
       else unit.pixelDistanceCenter(route(place).center) < 80)
    ) place += 1
    reached(unit) = place
    route(place).center
  }

  override def units: Seq[FriendlyUnitInfo] = With.blackboard.escorts().flatMap(_.units)

  override def launch(): Unit = With.blackboard.escorts().foreach(escort =>
    escort.units
      .filterNot(unit =>
        unit.loaded ||
          (With.blackboard.ferry() ++ With.blackboard.wings()).exists(_.passenger.contains(unit)) ||
          With.blackboard.airlift().exists(_.passengers.contains(unit))
      )
      .foreach(command(_, escort))
  )

  private def command(unit: FriendlyUnitInfo, escort: Escort): Unit = {
    val intent = unit.intend(this)
      .setTerminus(Jumps.toward(unit.pixel, escort.to))
      .setCanFight(escort.target.isDefined)
      .setCanFlee(escort.target.isEmpty)

    // Set down where they are wanted, they stay: the usual retreat would climb back into the Shuttle. So do those a few
    // tiles outside it, where the Shuttle may have let them out
    if (With.blackboard.airlift().exists(_.zone.exists(_.expand(6, 6).contains(unit.tile))))
      intent.setAction(new Stand(escort.to))
    else if (escort.going && escort.attack && escort.route.nonEmpty && unit.canAttack)
      intent.setAction(new AttackAlong(next(unit, escort.route)))
    else if (escort.going && escort.route.nonEmpty)
      intent.setAction(new Stand(next(unit, escort.route), if (escort.units.size == 1) 20 else 64))
    else if (
      escort.going && escort.target.isEmpty && escort.units.size == 1 &&
      unit.pixelDistanceCenter(escort.to) < 32 * 5
    ) intent.setAction(new Stand(escort.to, 12)) // The usual walk ends two tiles short
    else if (escort.target.isEmpty) intent.setAction(KeepBack)
    if (escort.target.isDefined) intent.setAttack(escort.target)

    if (escort.going && With.framesSince(told) > 240) {
      told = With.frame
      val who = units.map(each =>
        f"${each.unitClass} at ${each.tile} ${each.order} health ${each.hitPoints}+${each.shieldPoints}"
      )
      With.logger.debug("CAMPAIGN escort " + who.mkString("; "))
    }
  }
}

/** Along the way, but striking whoever is met: those who only walk past a camp are shot down there. */
class AttackAlong(to: Pixel) extends Action {
  override protected def perform(unit: FriendlyUnitInfo): Unit = {
    val body = unit.bwapiUnit
    val old  = AttackAlong.sent.getOrElse(unit, (to, -1000))
    if (
      With.framesSince(old._2) >= 12 &&
      (old._1 != to || body.isIdle || body.getOrder == bwapi.Order.PlayerGuard ||
        body.getOrder == bwapi.Order.HoldPosition || With.framesSince(old._2) > 240)
    ) { AttackAlong.sent(unit) = (to, With.frame); body.attack(to.bwapi) }
  }
}
object AttackAlong { private val sent = new scala.collection.mutable.HashMap[FriendlyUnitInfo, (Pixel, Int)] }

/** Be here, whatever happens. A door can be so small that somebody two tiles off has not come in. */
class Stand(at: Pixel, near: Int = 64) extends Action {
  override protected def perform(unit: FriendlyUnitInfo): Unit =
    if (unit.pixelDistanceCenter(at) <= near) Commander.hold(unit)
    else if (Stand.stuck(unit)) {
      if (With.framesSince(Stand.ordered.getOrElse(unit, -1000)) >= 48) {
        Stand.ordered(unit) = With.frame
        unit.bwapiUnit.move(at.bwapi)
      }
    } else {
      unit.agent.decision.set(at)
      Commander.move(unit)
    }
}

/** Among many buildings the usual walk can end in the open. The game itself knows the way: whoever has not moved for
  * three seconds is left to it for ten.
  */
object Stand {
  private val still   = new scala.collection.mutable.HashMap[FriendlyUnitInfo, (Pixel, Int)]
  private val until   = new scala.collection.mutable.HashMap[FriendlyUnitInfo, Int]
  private val ordered = new scala.collection.mutable.HashMap[FriendlyUnitInfo, Int]

  private def stuck(unit: FriendlyUnitInfo): Boolean = {
    if (!still.get(unit).exists(_._1.pixelDistance(unit.pixel) < 24)) still(unit) = (unit.pixel, With.frame)
    if (With.framesSince(still(unit)._2) > 72 && With.frame >= until.getOrElse(unit, 0)) {
      until(unit) = With.frame + 240
      With.logger.debug(f"CAMPAIGN ${unit.unitClass} stands still at ${unit.tile}: the game finds the way")
    }
    With.frame < until.getOrElse(unit, 0)
  }
}

/** Stay out of the fight, but help it with storms from behind. */
object KeepBack extends Action {

  /** When each caster last cast. */
  private val last = new mutable.HashMap[FriendlyUnitInfo, Int]

  override protected def perform(unit: FriendlyUnitInfo): Unit = {
    if (With.framesSince(last.getOrElse(unit, -1000)) < 24) return // Casting
    if (With.framesSince(last.getOrElse(unit, -1000)) > 60) storm(unit)
    if (With.framesSince(last.getOrElse(unit, -1000)) > 24 && unit.ready) Idle.delegate(unit)
  }

  /** Where a storm hurts them most, if it is worth the energy. */
  private def storm(unit: FriendlyUnitInfo): Unit =
    if (With.self.hasTech(Protoss.PsionicStorm) && unit.energy >= Protoss.PsionicStorm.energyCost) {
      val foes = With.units.enemy
        .filter(enemy =>
          enemy.visible
            && !enemy.unitClass.isBuilding
            && !enemy.invincible
            && enemy.pixelDistanceCenter(unit) < 32 * 11
        )
        .toVector
      val ours = With.units.ours
        .filter(friend => !friend.unitClass.isBuilding && friend.pixelDistanceCenter(unit) < 32 * 13)
        .toVector

      def value(pixel: Pixel): Double = {
        val harm = foes.view
          .filter(_.pixelDistanceCenter(pixel) < 52)
          .map(enemy => Math.min(100, enemy.totalHealth) * (if (Zerg.InfestedTerran(enemy)) 3 else 1))
          .sum
        val loss = ours.view
          .filter(_.pixelDistanceCenter(pixel) < 60)
          .map(friend => Math.min(100, friend.totalHealth))
          .sum
        harm - 2.0 * loss
      }

      val between = foes.flatMap(one =>
        foes
          .filter(other => other != one && other.pixelDistanceCenter(one) < 96)
          .map(other => one.pixel.midpoint(other.pixel))
      )
      val spots = foes.map(_.pixel) ++ between
      Maff.maxBy(spots.filter(_.pixelDistance(unit.pixel) < 32 * 9))(value)
        .filter(value(_) >= 100)
        .foreach(spot => {
          unit.bwapiUnit.useTech(bwapi.TechType.Psionic_Storm, spot.bwapi)
          last(unit) = With.frame
          With.logger.debug(
            f"CAMPAIGN storm at ${spot.tile} worth ${value(spot)}%.0f, energy ${unit.energy}"
          )
        })
    }
}
