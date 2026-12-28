package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile}
import Micro.Actions.Action
import ProxyBwapi.Races.Terran
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Tactics.Tactic
import bwapi.Order
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** From "flight" in plans/<mission>.json: {"who": [BWAPI types], "ships": n, "route": [[x,y],...]}. Once there are n
  * Dropships, one takes these people aboard, and all of them fly the route together, the empty ones ahead to be shot
  * at. At its end they set down.
  *
  *   after   a second before which they do not leave
  *   spots   [[x,y],...] where one of these people has to stand, each for himself. Then every Dropship takes "seats" of
  *           them and sets them down on a spot that is still to be done, and whoever is out walks to the nearest of
  *           those. A spot is done when its Beacon is ours. The next flight goes when there are so many Dropships again
  *   gather  [[x,y]], a quiet place of the route where they close up again (20 seconds at most), and share out the
  *           spots anew among those left
  *   by      more routes; the Dropships of one flight share them out, so that not all of them meet the same Scourge
  */
case class Flight(
    who: Set[String],
    ships: Int,
    route: Vector[Tile],
    after: Int,
    spots: Vector[Tile] = Vector.empty,
    seats: Int = 8,
    by: Vector[Vector[Tile]] = Vector.empty,
    gather: Option[Tile] = None
)
object Flight {
  var now: Option[Flight] = None

  /** They wait at home for the flight and take part in no fight. */
  def keeps(u: FriendlyUnitInfo): Boolean =
    now.exists(f => f.spots.nonEmpty && f.who.contains(u.unitClass.bwapiType.toString))

  def read(plan: Json): Unit = now = Option(plan.at("flight")).filter(_.isObject).map(j =>
    Flight(
      j.at("who").asJsonList.asScala.map(_.asString).toSet,
      j.at("ships").asInteger,
      Goal.tiles(j.at("route")),
      Option(j.at("after")).map(_.asInteger.intValue).getOrElse(0),
      Goal.tiles(j.at("spots")),
      Option(j.at("seats")).map(_.asInteger.intValue).getOrElse(8),
      Option(
        j.at("by")
      ).filter(_.isArray).map(_.asJsonList.asScala.map(Goal.tiles).toVector).getOrElse(Vector.empty),
      Goal.tiles(j.at("gather")).headOption
    )
  )
}

/** Carries out the blackboard's flight. */
class TacticFlight extends Tactic {
  private val asked                          = new mutable.HashMap[FriendlyUnitInfo, Int]
  private val at                             = new mutable.HashMap[FriendlyUnitInfo, Int]
  private val fleet                          = new mutable.HashSet[FriendlyUnitInfo]
  private var host: Option[FriendlyUnitInfo] = None
  private var away                           = false
  private var leftAt                         = 0
  private var told                           = -1000

  private val done    = new mutable.HashSet[Tile]
  private val place   = new mutable.HashMap[FriendlyUnitInfo, FriendlyUnitInfo] // Who sits in which Dropship
  private val leg     = new mutable.HashMap[FriendlyUnitInfo, Vector[Tile]]
  private var flown   = 0
  private var formed  = false
  private var closed  = false
  private var closeAt = 0
  private def toSpots(f: Flight): Unit = {
    if (With.frame % 12 == 0) f.spots.filterNot(done.contains).filter(t =>
      With.game.self.getUnits.asScala.exists(b =>
        b.getType.isBeacon && Pixel(b.getX, b.getY).pixelDistance(t.center) < 32 * 3
      )
    ).foreach(t => {
      done += t
      With.logger.debug(f"CAMPAIGN flight: $t is done, ${f.spots.size - done.size} to go")
    })
    val open = f.spots.filterNot(done.contains)
    if (open.isEmpty) { lock.release(); return }
    val people =
      With.units.ours.filter(u => u.complete && f.who.contains(u.unitClass.bwapiType.toString)).toVector
    val home                               = With.geography.home.center
    def over(u: FriendlyUnitInfo): Boolean = !u.loaded &&
      f.spots.exists(_.center.pixelDistance(u.pixel) < 32 * 25)
    val ships = With.units.ours.filter(u => Terran.Dropship(u) && u.complete).toVector.sortBy(_.id)
    fleet.filterNot(_.alive).toVector.foreach(u => {
      With.logger.debug(f"CAMPAIGN flight: a Dropship fell at ${u.tile}, leg ${at.getOrElse(u, 0)}")
      fleet.remove(u)
      place.filter(_._2 == u).keys.toVector.foreach(place.remove)
    })
    place.keys.filterNot(_.alive).toVector.foreach(place.remove)
    if (away && !fleet.exists(_.loadedUnits.nonEmpty) || fleet.isEmpty) {
      if (away) With.logger.debug(
        f"CAMPAIGN flight $flown is over: ${fleet.size} Dropships left, ${people.count(over)} set down, done ${done.mkString(" ")}"
      )
      away = false
      fleet.clear()
      place.clear()
      at.clear()
      leg.clear()
    }
    val free = people.filterNot(over)
    if (
      !away && fleet.isEmpty && ships.size >= f.ships && free.size >= f.ships * f.seats &&
      With.frame >= 24 * f.after
    ) {
      fleet ++= ships
      flown += 1
      leftAt = With.frame
      With.logger.debug(
        f"CAMPAIGN flight $flown: ${ships.size} Dropships and ${free.size} to carry, to ${open.mkString(" ")}"
      )
      val ways = f.route +: f.by
      ships.zipWithIndex.foreach { case (d, i) => leg(d) = ways(i % ways.size) :+ open(i % open.size) }
      free.sortBy(_.pixelDistanceCenter(home)).take(ships.size * f.seats).zipWithIndex.foreach {
        case (u, i) => place(u) = ships(i % ships.size)
      }
    }
    val walking = people.filter(over)
    if (fleet.isEmpty && walking.isEmpty) { lock.release(); return }
    val taken = place.keySet.toSet
    lock.setMatcher({
      case u: FriendlyUnitInfo => fleet.contains(u) || taken.contains(u) || walking.contains(u)
      case _                   => false
    }).acquire()
    def order(u: FriendlyUnitInfo, every: Int, due: => Boolean, command: => Unit): Unit =
      if (lock.units.contains(u)) u.intend(this).setCanFight(false).setAction(new Once(due, every, command))
    // Those who are out: first one for each spot, the others to the nearest
    var left = open
    walking.sortBy(u => open.map(_.center.pixelDistance(u.pixel)).min).foreach(u => {
      val to = (if (left.nonEmpty) left else open).minBy(_.center.pixelDistance(u.pixel))
      left = left.filterNot(_ == to)
      order(u, 12, true, u.bwapiUnit.move(to.center.bwapi))
    })
    if (!away) {
      val late = place.keys.filterNot(_.loaded).toVector
      if (late.isEmpty || With.framesSince(leftAt) > 24 * 60) {
        away = true
        formed = false
        closed = f.gather.isEmpty
        closeAt = 0
        leftAt = With.frame
        With.logger.debug(f"CAMPAIGN flight $flown: off we go, ${late.size} left behind")
        late.foreach(place.remove)
      } else {
        late.foreach(u => order(u, 48, true, u.bwapiUnit.rightClick(place(u).bwapiUnit)))
        fleet.foreach(d =>
          order(
            d,
            24,
            true,
            late.filter(place(_) == d).sortBy(_.pixelDistanceCenter(d)).headOption.foreach(u =>
              d.bwapiUnit.load(u.bwapiUnit)
            )
          )
        )
      }
    } else if (
      !formed && fleet.exists(d => d.pixelDistanceCenter(leg(d).head.center) > 32 * 3) &&
      With.framesSince(leftAt) < 24 * 40
    )
      // A Spore Colony shoots at one of them at a time, so all together take little more damage than one alone
      fleet.foreach(d =>
        order(
          d,
          24,
          d.pixelDistanceCenter(leg(d).head.center) > 32,
          d.bwapiUnit.move(leg(d).head.center.bwapi)
        )
      )
    else {
      if (!formed) { formed = true; With.logger.debug(f"CAMPAIGN flight $flown: all together") }
      fleet.toVector.sortBy(_.id).zipWithIndex.foreach { case (d, n) =>
        // Somebody else may have done its spot on the way
        if (done.contains(leg(d).last)) leg(d) = leg(d).dropRight(1) :+ open(n % open.size)
        val way  = leg(d)
        val stop = if (closed) way.size
        else way.indexWhere(f.gather.contains) match { case -1 => way.size; case n => n }
        while (
          at.getOrElse(d, 0) < Math.min(way.size - 1, stop) &&
          d.pixelDistanceCenter(way(at.getOrElse(d, 0)).center) < 32 * 4
        ) at(d) = at.getOrElse(d, 0) + 1
        val i   = at.getOrElse(d, 0)
        val end = way.last.center
        if (!closed && i == stop && d.pixelDistanceCenter(way(i).center) < 32 * 4 && closeAt == 0)
          closeAt = With.frame
        if (
          !closed && closeAt > 0 &&
          (With.framesSince(closeAt) > 24 * 20 ||
            fleet.filter(_.loadedUnits.nonEmpty).forall(_.pixelDistanceCenter(f.gather.get.center) < 32 * 3))
        ) {
          closed = true
          fleet.filter(_.loadedUnits.nonEmpty).toVector.sortBy(_.id).zipWithIndex.foreach { case (s, k) =>
            leg(s) = leg(s).dropRight(1) :+ open(k % open.size)
          }
          With.logger.debug(f"CAMPAIGN flight $flown: ${fleet.size} close up at ${f.gather.get}")
        }
        if (d.loadedUnits.isEmpty) order(d, 24, true, d.bwapiUnit.move(home.bwapi))
        else if (i < way.size - 1) order(d, 8, true, d.bwapiUnit.move(way(i).center.bwapi))
        else if (d.pixelDistanceCenter(end) > 64) order(d, 8, true, d.bwapiUnit.move(end.bwapi))
        else order(d, 24, d.bwapiUnit.getOrder != Order.Unload, d.bwapiUnit.unloadAll())
      }
    }
    if (With.framesSince(told) > 120) {
      told = With.frame
      With.logger.debug(f"CAMPAIGN flight $flown: " + fleet.toVector.map(u =>
        f"${u.tile} ${u.hitPoints} with ${u.loadedUnits.size} leg ${at.getOrElse(u, 0)}"
      ).mkString(", ") + f"; walking ${walking.map(_.tile).mkString(" ")}; near " +
        With.units.enemy.filter(e =>
          e.visible && e.canAttackAir && fleet.exists(_.pixelDistanceCenter(e) < 32 * 8)
        ).groupBy(_.unitClass.toString).map(g => g._1 + " " + g._2.size).mkString(", "))
    }
  }

  override def launch(): Unit = Flight.now.filter(_ => Campaign.active && With.frame > 24).foreach(f =>
    if (f.spots.nonEmpty) toSpots(f)
    else {
      val ships = With.units.ours.filter(u => Terran.Dropship(u) && u.complete).toVector.sortBy(u =>
        (-u.hitPoints, u.id)
      )
      val people =
        With.units.ours.filter(u => u.complete && f.who.contains(u.unitClass.bwapiType.toString)).toVector
      fleet.filterNot(_.alive).toVector.foreach(fleet.remove)
      if (fleet.isEmpty) {
        away = false
        at.clear()
        if (people.nonEmpty && ships.size >= f.ships && With.frame >= 24 * f.after) {
          fleet ++= ships
          host = ships.headOption
          With.logger.debug(f"CAMPAIGN flight: ${ships.size} Dropships and ${people.size} to carry")
        }
      }
      if (fleet.nonEmpty && people.nonEmpty) {
        if (!host.exists(_.alive)) host = Maff.maxBy(fleet)(_.hitPoints)
        val ship   = host.get
        val aboard = people.forall(_.loaded)
        val end    = f.route.last.center
        val landed = away && people.exists(_.pixelDistanceCenter(end) < 32 * 6) &&
          people.forall(p => !p.loaded)
        if (aboard && !away) {
          away = true
          leftAt = With.frame
          With.logger.debug("CAMPAIGN flight: all aboard, off we go")
        }
        lock.setMatcher({
          case u: FriendlyUnitInfo => fleet.contains(u) || people.contains(u)
          case _                   => false
        }).acquire()
        def order(u: FriendlyUnitInfo, every: Int, due: => Boolean, command: => Unit): Unit =
          u.intend(this).setCanFight(false).setAction(new Once(due, every, command))
        if (!away || !aboard && !landed) {
          people.filterNot(_.loaded).foreach(p => order(p, 48, true, p.bwapiUnit.rightClick(ship.bwapiUnit)))
          if (!away)
            order(ship, 24, true, people.find(!_.loaded).foreach(p => ship.bwapiUnit.load(p.bwapiUnit)))
        }
        if (away) fleet.toVector.sortBy(_.id).zipWithIndex.foreach { case (u, n) =>
          while (
            at.getOrElse(u, 0) < f.route.size - 1 &&
            u.pixelDistanceCenter(f.route(at.getOrElse(u, 0)).center) < 32 * 3
          ) at(u) = at.getOrElse(u, 0) + 1
          val i = at.getOrElse(u, 0)
          if (i < f.route.size - 1 || u.pixelDistanceCenter(end) > 32 * 2) {
            // The one with the passengers keeps a little behind
            val wait = u == ship && fleet.size > 1 &&
              (With.framesSince(leftAt) < 60 || fleet.forall(o => o == u || at.getOrElse(o, 0) < i))
            order(
              u,
              8,
              true,
              if (wait) u.bwapiUnit.stop()
              else u.bwapiUnit.move((if (i == f.route.size - 1) end.add(32 * (n % 3 - 1), 0)
                                     else f.route(i).center).bwapi)
            )
          } else if (u == ship && u.loadedUnits.nonEmpty) order(
            u,
            24,
            u.bwapiUnit.getOrder != Order.Unload && u.bwapiUnit.getOrder != Order.MoveUnload,
            u.bwapiUnit.unloadAll(end.bwapi)
          )
          else order(u, 24, false, ())
        }
        if (With.framesSince(told) > 120) {
          told = With.frame
          With.logger.debug("CAMPAIGN flight: " + fleet.toVector.map(u =>
            f"${u.tile} ${u.hitPoints}${if (u == ship) f" with ${u.loadedUnits.size}" else ""} leg ${at.getOrElse(u, 0)}"
          ).mkString(", ") + "; near " +
            With.units.enemy.filter(e =>
              e.visible && e.canAttackAir && e.pixelDistanceCenter(ship) < 32 * 10
            ).groupBy(_.unitClass.toString).map(g => g._1 + " " + g._2.size).mkString(", "))
        }
      }
    }
  )

  private class Once(due: => Boolean, every: Int, command: => Unit) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit =
      if (With.framesSince(asked.getOrElse(u, -1000)) > every && due) {
        asked(u) = With.frame
        command
      }
  }
}
