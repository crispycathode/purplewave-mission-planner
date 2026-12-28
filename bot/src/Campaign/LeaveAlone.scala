package Campaign

import Lifecycle.With
import Micro.Actions.Action
import Micro.Agency.Commander
import ProxyBwapi.UnitInfo.FriendlyUnitInfo

/** Fighters who come near buildings that must stand turn back. Otherwise an army that chases somebody into such a town
  * shoots at whatever stands there, and the mission is lost with the first building that falls, whoever shot it.
  */
object LeaveAlone extends Action {
  override def allowed(unit: FriendlyUnitInfo): Boolean =
    unit.canMove && unit.canAttack && !unit.unitClass.isWorker && !unit.unitClass.isBuilding &&
      Campaign.besideSpared(unit.pixel, 32 * 9) &&
      unit.pixelDistanceCenter(With.geography.home.center) > 32 * 9

  override protected def perform(unit: FriendlyUnitInfo): Unit = {
    unit.agent.toAttack = None
    unit.agent.decision.set(With.geography.home.center)
    Commander.move(unit)
  }
}
