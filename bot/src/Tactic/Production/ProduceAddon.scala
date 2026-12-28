package Tactic.Production

import Lifecycle.With
import Macro.Requests.RequestBuildable
import Micro.Agency.BuildIntent
import Planning.ResourceLocks.{LockCurrency, LockCurrencyFor, LockUnits}
import ProxyBwapi.UnitClasses.UnitClass
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Utilities.UnitCounters.CountOne
import Utilities.UnitFilters.IsAll
import Utilities.UnitPreferences.PreferIdle

class ProduceAddon(buildableAddon: RequestBuildable, expectedFramesArg: Int) extends Production {
  setRequest(buildableAddon, expectedFramesArg)
  def addonClass    : UnitClass     = request.unit.get
  val currencyLock  : LockCurrency  = new LockCurrencyFor(this, addonClass)
  val builderLock   : LockUnits     = new LockUnits(this,
    IsAll(addonClass.whatBuilds._1, _.addon.filter(addonClass).forall(_.producer.contains(this)), roomy),
    PreferIdle,
    CountOne)

  /** A building the mission placed may have no room beside it: the order would be refused for ever, and the money kept. */
  private def roomy(u: UnitInfo): Boolean = ! Campaign.Campaign.active || u.addon.isDefined || {
    val t = u.tileTopLeft.add(4, 1)
    Seq(t, t.add(1, 0), t.add(0, 1), t.add(1, 1)).forall(a => a.valid && With.game.isBuildable(a.x, a.y) && ! a.units.exists(b => b.unitClass.isBuilding && ! b.flying)) }

  def builder: Option[FriendlyUnitInfo] = builderLock.units.headOption
  override def trainee: Option[FriendlyUnitInfo] = builder.flatMap(_.addon).filter(addonClass).flatMap(_.friendly)
  override def isComplete: Boolean = trainee.exists(_.aliveAndComplete)
  override def hasSpent: Boolean = trainee.isDefined

  override def onUpdate(): Unit = {
    trainee.foreach(_.setProducer(this))
    if (hasSpent || currencyLock.acquire()) {
      builderLock.acquire()
      if (trainee.isEmpty) {
        builder.foreach(b => b.intend(this).addBuild(BuildIntent(addonClass, b.tileTopLeft, startNow = true)))
      }
    }
  }
}
