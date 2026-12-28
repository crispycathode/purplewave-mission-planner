package Macro.Scheduling

import Macro.Requests.{RequestAutosupply, RequestBuildable}
import ProxyBwapi.UnitClasses.UnitClasses

import scala.collection.mutable

class Scheduler {
  private val _requests = new mutable.ArrayBuffer[ScheduleItem]

  def reset(): Unit = {
    _requests.clear()
  }

  def request(requester: Any, theRequest: RequestBuildable): Unit = {
    if (theRequest.unit.exists(u => u != UnitClasses.None && ! Campaign.Campaign.canMake(u))) return
    if (theRequest.unit.exists(u => ! u.isBuilding && u.gasValue > 0) && Campaign.Campaign.savingGas) return
    // Nor what the mission forbids to research: the money would be kept for it for ever
    if (theRequest.tech.exists( ! Campaign.Campaign.canResearch(_)) || theRequest.upgrade.exists(Campaign.Campaign.mostLevels(_) < theRequest.quantity)) return
    if (theRequest.tech.isDefined || theRequest.quantity > 0 || theRequest == RequestAutosupply) {
      _requests += ScheduleItem(requester, theRequest)
    }
  }

  def requests: Vector[ScheduleItem] = {
    _requests.toVector
  }
}
