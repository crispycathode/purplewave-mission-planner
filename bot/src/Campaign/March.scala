package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.Pixel
import Micro.Actions.{Action, Idle}
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import bwapi.Order

/** Go there together, whatever is in the way.
  *
  * Walking uses the game's own route finding, which manages stairs, doors and crowds that squad steering does
  * not. Those well ahead of the rest wait. A fixed defence is attacked by everybody at once. Against anything
  * that moves, units fight as they usually do.
  */
class March(squad: Seq[FriendlyUnitInfo], to: Pixel) extends Action {
  private val fighters = squad.view.filter(_.canAttack).toVector

  /** How far the middle one of the army still has to go. */
  private val middle =
    if (fighters.isEmpty) 0.0
    else fighters.map(_.pixel.groundPixels(to)).sorted.apply(fighters.size / 2)

  /** How far one may be ahead of the middle. A big army is a long column: if its head waited at ten tiles it would
    * stop on the ramp and shut in the rest.
    */
  private val ahead  = 32 * (10 + Math.max(0, fighters.size - 12) / 2)
  private val center = if (fighters.isEmpty) to else Maff.exemplar(fighters.map(_.pixel))

  /** The nearest building that shoots at us. */
  private val fort: Option[UnitInfo] = Maff.minBy(With.units.enemy.filter(enemy =>
    enemy.unitClass.isBuilding
      && enemy.canAttackGround
      && enemy.likelyStillThere
      && enemy.pixelDistanceCenter(center) < 32 * 16
  ))(_.pixelDistanceCenter(center))

  /** Whether three quarters of us stand near the fort. */
  private val gathered =
    fort.exists(building =>
      fighters.count(_.pixelDistanceCenter(building) < 32 * 14) * 4 >= fighters.size * 3
    )

  override protected def perform(unit: FriendlyUnitInfo): Unit = {
    val body = unit.bwapiUnit
    // Not every frame, or the unit would do nothing but begin its order again
    val refresh = body.isIdle || body.getOrder == Order.HoldPosition || (With.frame + unit.id) % 48 == 0

    def hold(): Unit = if (body.getOrder != Order.HoldPosition) body.holdPosition()

    if (!unit.canAttack) {
      if (unit.matchups.threats.nonEmpty || unit.pixelDistanceCenter(center) < 32 * 6) Idle.delegate(unit)
      else if (refresh) body.move(center.bwapi)
    } else if (
      unit.matchups.threats.exists(threat =>
        !threat.unitClass.isBuilding && threat.pixelsToGetInRange(unit) < 96
      )
      || unit.matchups.targetsInRange.exists(!_.unitClass.isBuilding)
    ) {
      Idle.delegate(unit)
    } else if (fort.isDefined) {
      if (gathered) {
        if (fort.get.visible) {
          if (refresh || body.getOrderTarget != fort.get.bwapiUnit) body.attack(fort.get.bwapiUnit)
        } else if (refresh) body.attack(fort.get.pixel.bwapi)
      } else if (unit.pixelDistanceCenter(fort.get) < 32 * 11) {
        // Wait for the others just out of its reach
        if (unit.pixelDistanceCenter(fort.get) < 32 * 9) { if (refresh) body.move(center.bwapi) }
        else hold()
      } else if (refresh) body.attack(to.bwapi)
    } else if (unit.pixel.groundPixels(to) < middle - ahead) hold()
    else if (refresh) body.attack(to.bwapi)
  }
}
