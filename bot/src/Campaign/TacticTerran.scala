package Campaign

import Lifecycle.With
import Mathematics.Maff
import Micro.Actions.Action
import Planning.ResourceLocks.LockUnits
import ProxyBwapi.Races.Terran
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Tactics.Tactic
import bwapi.Order

import scala.collection.mutable

/** What a Terran base needs in a mission besides production: Marines in the Bunkers at home, and SCVs who repair
  * buildings. Vehicles come home to be repaired by themselves (GetRepairedMobile).
  */
class TacticTerran extends Tactic {
  private val crews    = new mutable.HashMap[FriendlyUnitInfo, Vector[FriendlyUnitInfo]]
  private val menders  = new mutable.HashMap[FriendlyUnitInfo, FriendlyUnitInfo]
  private val crewLock = new LockUnits(this)
  private val mendLock = new LockUnits(this)
  private val asked    = new mutable.HashMap[FriendlyUnitInfo, Int]

  override def launch(): Unit =
    if (Campaign.active && With.self.isTerran && With.frame > 24) { man(); mend() }

  /** A building the mission is lost with, far from our bases. Its Bunkers are manned and its SCVs stay to repair. */
  private def wards: Vector[FriendlyUnitInfo] = With.units.ours.filter(b =>
    b.unitClass.isBuilding && Campaign.plan.exists(_.treasured(b)) &&
      !With.units.ours.exists(h => h.unitClass.isTownHall && h.pixelDistanceCenter(b) < 32 * 22)
  ).toVector

  private def atWard(u: FriendlyUnitInfo): Boolean = wards.exists(_.pixelDistanceCenter(u) < 32 * 14)
  private def home(b: FriendlyUnitInfo): Boolean   = atWard(b) ||
    With.units.ours.exists(h => h.unitClass.isTownHall && h.pixelDistanceCenter(b) < 32 * 22)

  private def man(): Unit = {
    val bunkers = With.units.ours.filter(b => Terran.Bunker(b) && b.complete && home(b)).toVector
    crews.keys.filterNot(bunkers.contains).toVector.foreach(crews.remove)
    bunkers.foreach(b => crews(b) = crews.getOrElse(b, Vector.empty).filter(_.alive))
    if (With.frame % 12 == 0) {
      // Whoever sits in one already stays, and the Bunkers are filled by turns
      bunkers.foreach(b =>
        crews(b) = (crews(b) ++ b.loadedUnits.filterNot(u => crews.values.exists(_.contains(u)))).take(4)
      )
      for (round <- 1 to 4; b <- bunkers) if (crews(b).size < round)
        Maff.minBy(With.units.ours.filter(u =>
          Terran.Marine(u) && u.complete && !u.loaded && !crews.values.exists(_.contains(u)) &&
            Campaign.mayRecruit(u) && u.pixelDistanceCenter(b) < 32 * (if (atWard(b)) 14 else 45)
        ))(_.pixelDistanceCenter(b)).foreach(u => crews(b) = crews(b) :+ u)
    }
    val all = crews.values.flatten.toSet
    if (all.isEmpty) { crewLock.release(); return }
    crewLock.setMatcher({ case u: FriendlyUnitInfo => all.contains(u); case _ => false }).acquire()
    crews.foreach { case (b, crew) =>
      crew.foreach(u =>
        if (crewLock.units.contains(u))
          u.intend(this).setAction(new Once(!u.loaded, 48, u.bwapiUnit.rightClick(b.bwapiUnit)))
      )
    }
  }

  private def mend(): Unit = {
    val stay = With.units.ours.filter(u => Terran.SCV(u) && u.complete && !u.loaded && atWard(u)).toVector
    if (With.frame % 12 == 0) {
      menders.filter(m =>
        !m._1.alive || !m._2.alive || m._2.hitPoints >= m._2.unitClass.maxHitPoints
      ).keys.toVector.foreach(menders.remove)
      val scvs = With.units.ours.count(Terran.SCV)
      val hurt = With.units.ours.filter(b =>
        b.unitClass.isBuilding && b.complete && !b.flying && b.unitClass.isTerran &&
          b.hitPoints <
          b.unitClass.maxHitPoints *
          (if (b.isAny(Terran.Bunker, Terran.MissileTurret) || Campaign.plan.exists(_.treasured(b))) 0.95
           else 0.7)
      ).toVector
        .sortBy(b => (!Terran.Bunker(b), b.hitPoints.toDouble / b.unitClass.maxHitPoints))
      if (With.self.minerals > 0) hurt.foreach(b => {
        val want = if (Terran.Bunker(b)) 3 else 2
        while (
          menders.count(_._2 == b) < want && menders.size < Math.max(1, scvs / 3) && {
            val next = Maff.minBy(With.units.ours.filter(u =>
              Terran.SCV(u) && u.complete && !u.loaded && !menders.contains(u) && u.hitPoints > 25 &&
                u.intent.toBuild.isEmpty && u.intent.toFinish.isEmpty && !u.bwapiUnit.isConstructing &&
                u.pixelDistanceCenter(b) < 32 * 40
                && u.pixel.walkableTile.groundPixels(b.pixel.walkableTile) < 32 * 60
            ))(_.pixelDistanceCenter(b))
            next.foreach(menders(_) = b)
            next.isDefined
          }
        ) {}
      })
    }
    if (menders.isEmpty && stay.isEmpty) { mendLock.release(); return }
    mendLock.setMatcher({
      case u: FriendlyUnitInfo => menders.contains(u) || stay.contains(u)
      case _                   => false
    }).acquire()
    // At a ward they repair whatever needs it, Goliaths too, the building itself first of all
    stay.foreach(u =>
      if (mendLock.units.contains(u)) {
        val hurt = Maff.minBy(With.units.ours.filter(b =>
          b != u && b.complete && b.unitClass.isMechanical |
            b.unitClass.isBuilding && b.hitPoints < b.unitClass.maxHitPoints && atWard(b)
        ))(b =>
          (
            if (Campaign.plan.exists(_.treasured(b)) && b.unitClass.isBuilding) 0 else 1,
            b.hitPoints.toDouble / b.unitClass.maxHitPoints
          )
        )
        u.intend(this).setCanFight(false).setAction(new Once(
          hurt.isDefined && !u.bwapiUnit.isRepairing,
          24,
          u.bwapiUnit.repair(hurt.get.bwapiUnit)
        ))
      }
    )
    menders.filterNot(m => stay.contains(m._1)).foreach { case (u, b) =>
      if (mendLock.units.contains(u)) u.intend(this).setCanFight(false).setAction(new Once(
        !u.bwapiUnit.isRepairing || u.bwapiUnit.getOrder == Order.PlayerGuard,
        24,
        u.bwapiUnit.repair(b.bwapiUnit)
      ))
    }
  }

  private class Once(due: => Boolean, every: Int, command: => Unit) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit =
      if (due && With.framesSince(asked.getOrElse(u, -1000)) > every) {
        asked(u) = With.frame
        command
      }
  }
}
