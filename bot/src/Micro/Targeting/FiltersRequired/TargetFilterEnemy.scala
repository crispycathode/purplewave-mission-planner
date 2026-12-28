package Micro.Targeting.FiltersRequired

import Micro.Targeting.TargetFilter
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}

object TargetFilterEnemy extends TargetFilter {
  override def legal(actor: FriendlyUnitInfo, target: UnitInfo): Boolean = target.isEnemy && ! Campaign.Campaign.spares(target) && ! Campaign.Campaign.besideSpared(target.pixel, 32 * 5)
}
