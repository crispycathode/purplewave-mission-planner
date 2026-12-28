package Campaign

import Lifecycle.With
import Mathematics.Points.Pixel
import Micro.Actions.Action
import ProxyBwapi.Races.Terran
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Tactics.Tactic
import bwapi.{Order, TechType}

/** A worker who fetches a thing and takes it somewhere. It picks the thing up by walking onto it, and the game counts
  * what is carried as being where its carrier stands, so nothing is ever set down. Whoever dies with it lets it fall
  * there.
  *
  * @param via places to pass on the way
  */
case class Carry(worker: FriendlyUnitInfo, to: Pixel, doing: String, via: Vector[Pixel] = Vector.empty)
object Carry {
  def holds(u: FriendlyUnitInfo): Boolean = u.unitClass.isWorker && u.bwapiUnit.getPowerUp != null

  /** Where the thing lies, if we see it. */
  def lying(id: Int): Option[Pixel] = {
    val all = With.game.getAllUnits
    (0 until all.size).view.map(all.get(_)).find(u =>
      u.getType.ordinal == id && u.exists && u.isVisible
    ).map(u => new Pixel(u.getPosition))
  }
}

/** Carries out the blackboard's carry. Its worker is kept from mining and building by MissionPlanner.keepOut: one that
  * turns into a building sends the thing back to where it first lay.
  */
class TacticCarry extends Tactic {
  private var told                          = -1000
  private var doing                         = ""
  override def units: Seq[FriendlyUnitInfo] = With.blackboard.carry().map(_.worker).toSeq
  override def launch(): Unit               = With.blackboard.carry().foreach(c => {
    if (doing != c.doing) passed = 0
    while (passed < c.via.size && c.worker.pixelDistanceCenter(c.via(passed)) < 80) passed += 1
    if (c.via.nonEmpty) shield(c.worker, c.to)
    if (doing != c.doing || c.via.nonEmpty && With.framesSince(told) > 48 || With.framesSince(told) > 480) {
      doing = c.doing
      told = With.frame
      With.logger.debug(
        f"CAMPAIGN carry: ${c.worker.unitClass} ${c.worker.id} at ${c.worker.tile} ${c.doing} ${c.to.tile}, holds it ${Carry.holds(c.worker)}, health ${c.worker.hitPoints}"
      )
    }
    c.worker.intend(this).setTerminus(c.to).setCanFight(false).setCanFlee(false).setAction(new Walk(if (
      alone(c)
    ) c.worker.pixel
    else c.via.lift(passed).getOrElse(c.to)))
  })

  private var passed = 0

  /** The Science Vessel may come from the other end of the base: nobody sets out before it is there. */
  private def alone(c: Carry): Boolean = c.via.nonEmpty && passed == 0 && With.units.ours.exists(v =>
    Terran.ScienceVessel(v) && v.complete && v.energy >= 100 && v.pixelDistanceCenter(c.worker) > 32 * 6
  )

  private var shielded = -10000

  /** A Science Vessel flies with whoever carries a thing along a given way, and casts its Defensive Matrix on him: as
    * soon as an enemy may shoot, and again when it is used up.
    */
  private def shield(u: FriendlyUnitInfo, to: Pixel): Unit =
    With.units.ours.filter(v => Terran.ScienceVessel(v) && v.complete).foreach(v =>
      v.intend(this).setCanFight(false).setAction(new Action {
        override protected def perform(v: FriendlyUnitInfo): Unit = {
          val body = u.bwapiUnit
          val seen = With.units.enemy.exists(e =>
            e.visible && !e.unitClass.isWorker && e.canAttackGround && e.pixelDistanceCenter(u) < 32 * 9
          )
          // The energy for the last one is kept for the end of the way, but it is cast before a Ghost there can lock
          // the Vessel down
          if (
            seen && v.energy >= 100 &&
            (if (v.energy >= 199) body.getDefenseMatrixPoints == 0
             else u.pixelDistanceCenter(to) < 32 * 23 &&
             body.getDefenseMatrixPoints < 200) &&
            With.framesSince(shielded) > 24
          ) {
            shielded = With.frame
            val ok = v.bwapiUnit.useTech(TechType.Defensive_Matrix, body)
            With.logger.debug(
              f"CAMPAIGN carry: Defensive Matrix for ${u.tile} from ${v.tile}, energy ${v.energy}, health ${u.hitPoints}, accepted $ok"
            )
          } else if (With.framesSince(shielded) > 24 && With.frame % 6 == 0) v.bwapiUnit.move(u.pixel.bwapi)
        }
      })
    )

  private class Walk(to: Pixel) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = {
      val body = u.bwapiUnit
      // The thing is taken by who comes within 24 pixels of its middle
      if (u.pixelDistanceCenter(to) > 8) {
        if (
          body.getOrder != Order.Move || body.getOrderTargetPosition.getDistance(to.bwapi) > 8 ||
          (With.frame + u.id) % 72 == 0
        ) body.move(to.bwapi)
      } else if (body.getOrder != Order.HoldPosition && !body.isIdle) body.stop()
    }
  }
}
