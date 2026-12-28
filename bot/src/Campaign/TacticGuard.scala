package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.Pixel
import Micro.Actions.Action
import ProxyBwapi.Races.Zerg
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Tactics.Tactic
import bwapi.{Order, UnitType}

/** Nydus Canals of ours as a way: one step instead of a hundred tiles past the enemy, on which small groups die one
  * after another (Zerg mission 8).
  */
object Canals {
  private var askedAt                                = -1000
  private var known                                  = Vector.empty[(FriendlyUnitInfo, Pixel)]
  private def all: Vector[(FriendlyUnitInfo, Pixel)] = {
    if (With.framesSince(askedAt) >= 24) {
      askedAt = With.frame
      known = With.units.ours.filter(c =>
        c.complete && c.unitClass.bwapiType == UnitType.Zerg_Nydus_Canal && c.bwapiUnit.getNydusExit != null
      ).map(c => (c, new Pixel(c.bwapiUnit.getNydusExit.getPosition))).toVector
    }
    known
  }

  /** How far it is on foot, by the best of the canals. */
  def way(from: Pixel, to: Pixel): Double =
    (all.filter(_._1.alive).map(c =>
      from.groundPixels(c._1.pixel.walkableTile) + c._2.walkableTile.center.groundPixels(to)
    ) :+ from.groundPixels(to)).min

  /** The canal to enter, if that way is at least 20 tiles shorter on foot. */
  def toward(u: FriendlyUnitInfo, to: Pixel): Option[FriendlyUnitInfo] =
    if (u.flying || u.unitClass.isBuilding || all.isEmpty) None
    else {
      def walk(a: Pixel, b: Pixel): Double = a.walkableTile.groundPixels(b.walkableTile)
      val best                             = all.filter(
        _._1.alive
      ).map(c => (c._1, walk(u.pixel, c._1.pixel) + walk(c._2, to))).sortBy(_._2).headOption
      best.filter(_._2 < walk(u.pixel, to) - 32 * 20).map(_._1)
    }
}

/** These units keep the enemy out of one place, for the mission is lost if he reaches it. */
case class Post(at: Pixel, units: Vector[FriendlyUnitInfo])

/** Carries out the blackboard's posts. The units are kept out of every squad by MissionPlanner.keepOut. */
class TacticGuard extends Tactic {
  private var told                          = 0
  override def units: Seq[FriendlyUnitInfo] = With.blackboard.posts().flatMap(_.units)
  override def launch(): Unit               = {
    With.blackboard.posts().foreach(p =>
      p.units.foreach(u => u.intend(this).setTerminus(p.at).setCanFlee(false).setAction(new Watch(p.at)))
    )
    if (With.blackboard.posts().nonEmpty && With.framesSince(told) > 1200) {
      told = With.frame
      With.logger.debug("CAMPAIGN posts: " + With.blackboard.posts().map(p =>
        p.at.tile + " " + p.units.map(u =>
          u.unitClass + (if (u.pixelDistanceCenter(p.at) < 32 * 6) "" else " on the way")
        ).mkString(", ")
      ).mkString("; "))
    }
  }

  private class Watch(at: Pixel) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = {
      val body = u.bwapiUnit
      val foe  = if (!u.canAttack) None
      else Maff.minBy(With.units.enemy.filter(e =>
        e.visible && !e.invincible && (if (e.flying) u.canAttackAir else u.canAttackGround) &&
          (e.detected || !e.cloaked) && e.pixelDistanceCenter(at) < 32 * 11
      ))(_.pixelDistanceEdge(u))
      val due = (With.frame + u.id) % 24 == 0
      if (foe.isDefined) {
        if (due || body.isIdle || body.getOrder == Order.Move) body.attack(foe.get.bwapiUnit)
      } else if (u.pixelDistanceCenter(at) > 32 * 3) {
        val canal = if (due) Canals.toward(u, at) else None
        if (canal.isDefined) {
          if (!body.getOrder.toString.contains("Nydus")) body.rightClick(canal.get.bwapiUnit)
        } else if (due) { if (u.canAttack) body.attack(at.bwapi) else body.move(at.bwapi) }
      }
    }
  }
}

/** Drones hatched at an outpost with nothing to mine go home through the canal, if there is one. In Zerg mission 8 half
  * of our larvae are at such an outpost.
  */
class TacticCanal extends Tactic {
  private def mine: Option[Pixel] =
    Maff.maxBy(With.geography.ourMiningBases)(_.mineralsLeft).map(Economy.foot(_).center)

  override def units: Seq[FriendlyUnitInfo] =
    if (!Campaign.active || !With.self.isZerg || Economy.barren.isEmpty) Seq.empty
    else
      With.units.ours.filter(u =>
        Zerg.Drone(u) && u.complete && !u.loaded && !Economy.atMine(u) &&
          mine.exists(Canals.toward(u, _).isDefined)
      ).toVector

  override def launch(): Unit = units.foreach(u =>
    mine.flatMap(Canals.toward(u, _)).foreach(c => u.intend(this).setCanFight(false).setAction(new Enter(c)))
  )

  private class Enter(canal: FriendlyUnitInfo) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit =
      if ((With.frame + u.id) % 12 == 0 && !u.bwapiUnit.getOrder.toString.contains("Nydus"))
        u.bwapiUnit.rightClick(canal.bwapiUnit)
  }
}
object TacticCanal {

  /** Whether a Drone hatched there gets to the minerals safely. */
  def opens(larva: FriendlyUnitInfo): Boolean =
    With.geography.ourMiningBases.exists(b => Canals.toward(larva, Economy.foot(b).center).isDefined)
}
