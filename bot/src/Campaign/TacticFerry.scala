package Campaign

import Lifecycle.With
import Mathematics.Points.Pixel
import Micro.Actions.Action
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Tactics.Tactic
import bwapi.Order

/** An Overlord that takes one of ours over ground nobody can walk, sets him down there and leaves, for he may have to
  * be alone. Without a passenger it flies to the place. Protoss use TacticAirlift.
  */
case class Ferry(
    overlord: FriendlyUnitInfo,
    passenger: Option[FriendlyUnitInfo],
    to: Pixel,
    by: Vector[Mathematics.Points.Tile] = Vector.empty,
    hold: Boolean = false,
    meet: Option[Mathematics.Points.Tile] = None,
    decoy: Boolean = false,
    after: Int = 24
)

/** Carries out the blackboard's ferry. Its units are kept out of every squad by MissionPlanner.keepOut. With "hold" the
  * passenger goes aboard and the Overlord waits where it is.
  */
class TacticFerry extends Tactic {
  private var told   = -1000
  private val passed = new scala.collection.mutable.HashMap[FriendlyUnitInfo, Int]
  private def next(u: FriendlyUnitInfo, f: Ferry): Pixel = {
    var i = passed.getOrElse(u, 0)
    while (
      i < f.by.size && u.pixelDistanceCenter(f.by(i).center) < 96 &&
      !(f.meet.contains(f.by(i)) &&
        !(StandingOrder.struck &&
          (f.decoy && f.passenger.isEmpty || With.framesSince(StandingOrder.struckAt) > f.after)))
    ) i += 1
    passed(u) = i
    // Behind the fighters all the way: ahead of them it is shot down at the meeting place
    if (f.meet.isDefined && !StandingOrder.struck && i < f.by.size) {
      val far = f.by(i).center.pixelDistance(f.to) + 32 * 6
      if (With.units.ours.count(m => m.flying && m.canAttack && m.pixelDistanceCenter(f.to) < far) < 12)
        return u.pixel
    }
    if (i < f.by.size) f.by(i).center else f.to
  }

  private def all: Seq[Ferry]               = With.blackboard.ferry().toSeq ++ With.blackboard.wings()
  override def units: Seq[FriendlyUnitInfo] =
    all.flatMap(f => f.overlord +: f.passenger.toSeq.filterNot(_.loaded))

  override def launch(): Unit = all.foreach(f => {
    if (!f.decoy && With.framesSince(told) > 240) {
      told = With.frame
      With.logger.debug(
        f"CAMPAIGN ferry: Overlord at ${f.overlord.tile} ${f.overlord.order}, passenger ${f.passenger.map(p =>
            f"${p.unitClass} at ${p.tile}, aboard ${p.loaded}"
          ).getOrElse("none")}, to ${f.to.tile}"
      )
    }
    (f.overlord +: f.passenger.toSeq.filterNot(_.loaded)).foreach(
      _.intend(this).setTerminus(f.to).setCanFight(false).setCanFlee(false).setAction(new Fly(f))
    )
  })

  private class Fly(f: Ferry) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = {
      val body = u.bwapiUnit
      val due  = (With.frame + u.id) % 48 == 0
      if (u == f.overlord) {
        if (f.passenger.exists(!_.loaded)) {
          // The Overlord goes all the way to him: from five tiles away it would wait for him, and he for it
          if (due) {
            if (u.pixelDistanceCenter(f.passenger.get) > 48) body.move(f.passenger.get.pixel.bwapi)
            else body.load(f.passenger.get.bwapiUnit)
          }
        } else if ((f.passenger.isDefined || f.decoy) && f.hold) { if (due && !body.isIdle) body.stop() }
        else if (u.pixelDistanceCenter(f.to) > (if (f.meet.isDefined) 48 else 16)) {
          val at = if (f.passenger.isDefined || f.decoy) next(u, f) else f.to
          if (due || body.isIdle || body.getOrderTargetPosition.getDistance(at.bwapi) > 32)
            body.move(at.bwapi)
        } else if (f.passenger.isDefined && (due || f.meet.isDefined && (With.frame + u.id) % 12 == 0)) {
          if (f.meet.isDefined) body.unload(f.passenger.get.bwapiUnit) else body.unloadAll(f.to.bwapi)
        }
      } else if (body.getOrder != Order.EnterTransport && body.getOrder != Order.HoldPosition && due)
        body.stop()
    }
  }
}
