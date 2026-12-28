package Tactic.Tactics

import Information.Geography.Types.Zone
import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Points}
import Mathematics.Shapes.Circle
import ProxyBwapi.Races.Zerg
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Assignment
import Utilities.UnitCounters.CountEverything

import scala.collection.mutable.ListBuffer

class TacticOverlords extends Tactic {
  
  lock
    .setMatcher(Zerg.Overlord)
    .setCounter(CountEverything)

  private val available: ListBuffer[FriendlyUnitInfo] = new ListBuffer[FriendlyUnitInfo]()

  lazy val zones: Vector[Zone] = With.geography.zones.sortBy(_.tiles.size)

  def launch(): Unit = {
    if ( ! With.self.isZerg) return

    available.clear()
    available ++= lock.acquire()

    val squads = With.squads.next.sortBy( - _.units.length)

    if (Campaign.Campaign.active) { stayHome(squads); return }

    Assignment.squadsPick(
      available,
      squads,
      minimumValue = 1.0)

    With.geography.ourBasesAndSettlements
      .sortBy(_.frameTaken)
      .map(_.townHallArea.center)
      .foreach(assign)

    (With.geography.preferredExpansionsOurs.headOption ++ With.geography.preferredExpansionsEnemy)
      .toVector
      .distinct
      .map(base =>
        base.peak
          .map(_.center)
          .getOrElse(Points.middle.project(base.townHallArea.center, Zerg.Overlord.sightPixels).clamp()))
      .foreach(assign)

    With.geography.ourBases
      .flatMap(_.peak.map(_.center))
      .foreach(assign)

    zones
      .flatMap(_.peak.map(_.center))
      .foreach(assign)

    Assignment.unitsPick(
      available,
      squads)
  }

  def assign(pixel: Pixel): Unit = {
    if (available.isEmpty) return
    val overlord = available.minBy(_.pixelDistanceCenter(pixel))
    available -= overlord
    overlord.intend(this).setTerminus(pixel)
  }
  
  /** Three fast Overlords stay over the heads of a marching army, whatever shoots at them: farther behind they are safe,
    * but then nobody sees the Dark Templar who cut the army down. */
  private def seeFor(squads: Seq[Tactic.Squads.Squad]): Unit = squads.find(s => s.isInstanceOf[Tactic.Squads.SquadAttack] && s.units.count( ! _.flying) >= 12).foreach(s => {
    val men = s.units.view.filter( ! _.flying).toVector.sortBy(_.pixelDistanceCenter(s.vicinity))
    Seq(0.1, 0.35, 0.6).map(q => men((q * men.size).toInt).pixel).foreach(to => if (available.nonEmpty) {
      val overlord = available.minBy(_.pixelDistanceCenter(to))
      available -= overlord
      overlord.intend(this).setTerminus(to).setCanFlee(false).setAction(new Over(to))
    })
  })
  private class Over(to: Pixel) extends Micro.Actions.Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = if (With.frame % 6 == 0 && u.pixelDistanceCenter(to) > 48) u.bwapiUnit.move(to.bwapi)
  }

  /** A mission gives its enemies guns that shoot at the sky from the start. An Overlord leaves home only to show the army what
    * it cannot see, and is there in time only with speed. The others wait over the minerals of the nearest base. */
  private def stayHome(squads: Seq[Tactic.Squads.Squad]): Unit = {
    if (Zerg.OverlordSpeed() && (With.units.existsEnemy(u => u.cloaked || u.burrowed) || available.size >= 12)) seeFor(squads) // With many to spare before the first is seen: from home they come too late
    if (Zerg.OverlordSpeed() || With.units.existsEnemy(u => u.cloaked || u.burrowed)) Assignment.squadsPick(available, squads, minimumValue = 1.0)
    val halls = With.geography.ourBases.filter(_.townHall.isDefined)
    available.sortBy(_.id).zipWithIndex.foreach { case (overlord, i) =>
      val spot = Maff.minBy(halls.map(_.heart.center))(overlord.pixelDistanceSquared).map(_.radiateRadians(i * 2.4, 24 * Math.sqrt(i))) // Spread a little
      overlord.intend(this).setTerminus(spot.map(_.clamp()).getOrElse(overlord.pixel))
    }
  }

  private def chillOut(overlord: FriendlyUnitInfo, count: Int): Unit = {
    val base = Maff.minBy(With.geography.ourBases.map(_.heart.center))(overlord.pixelDistanceSquared)
    val tile = base.map(b => Maff.sample(Circle(Math.sqrt(count).toInt).map(b.tile.add))).getOrElse(With.geography.home)
    overlord.intend(this).setTerminus(tile.center)
  }
}
