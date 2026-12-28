package Campaign

import Lifecycle.With
import Micro.Actions.Action
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Tactics.Tactic

/** An add-on whose building is destroyed first belongs to nobody, but still counts for a mission that wants it gone.
  * The bot itself no longer takes it for an enemy, so its army would go on without destroying it.
  */
object Orphans {

  /** Those the mission wants gone. */
  var wanted                           = Vector.empty[UnitInfo]
  private val by                       = new scala.collection.mutable.HashMap[Goal, Vector[UnitInfo]]
  def of(goal: Goal): Vector[UnitInfo] = {
    val found = if (!goal.unit.isNumber) Vector.empty
    else With.units.neutral.filter(u =>
      u.alive && u.unitClass.isAddon && goal.matches(u) &&
        goal.tiles.exists(t => u.pixelDistanceCenter(t.center) < 32 * 4)
    ).toVector
    if (found.nonEmpty && !by.get(goal).exists(_.nonEmpty))
      With.logger.debug(f"CAMPAIGN belongs to nobody now, but must go: " +
        found.map(u => f"${u.unitClass} ${u.tile}").mkString(", "))
    by(goal) = found
    wanted = by.values.flatten.toVector.distinct
    found
  }
}

/** The dozen nearest shoot at such a building while no enemy is near them. */
class TacticOrphans extends Tactic {
  private def target: Option[UnitInfo] =
    if (!Campaign.active) None else Orphans.wanted.find(u => u.alive && u.visible)

  override def units: Seq[FriendlyUnitInfo] = target.toVector.flatMap(t =>
    With.units.ours
      .filter(u =>
        u.complete && !u.loaded && u.canMove && !u.unitClass.isBuilding && !u.unitClass.isWorker &&
          !u.unitClass.isHero && u.unitClass.attacksGround && Campaign.mayRecruit(u) &&
          u.pixelDistanceCenter(t) < 32 * 16
          && !With.units.enemy.exists(e => e.visible && e.canAttack && e.pixelDistanceEdge(u) < 32 * 9)
      ).toVector.sortBy(_.pixelDistanceCenter(t)).take(12)
  )

  override def launch(): Unit =
    target.foreach(t => units.foreach(_.intend(this).setCanFlee(false).setAction(new Fell(t))))

  private class Fell(t: UnitInfo) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit =
      if ((With.frame + u.id) % 24 == 0 && u.bwapiUnit.getOrderTarget != t.bwapiUnit)
        u.bwapiUnit.attack(t.bwapiUnit)
  }
}
