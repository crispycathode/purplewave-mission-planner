package Campaign

import Information.Geography.Types.Base
import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import Micro.Actions.Action
import ProxyBwapi.Races.Terran
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Tactics.Tactic
import bwapi.Order

import scala.collection.mutable

/** Some missions put a Terran town where there is nothing to mine and no way out on foot. The whole town moves: a
  * Command Center flies to the nearest free base with minerals, the Dropships bring everybody who walks, and the other
  * buildings follow.
  */
class TacticRelocate extends Tactic {
  private val asked = new mutable.HashMap[FriendlyUnitInfo, Int]
  private val spots = new mutable.HashMap[FriendlyUnitInfo, Tile]
  private val seats = new mutable.HashMap[FriendlyUnitInfo, FriendlyUnitInfo] // Who goes with which Dropship
  private var site: Option[Base] = None
  private var over               = false
  private var told               = -10000
  private val aside              = new mutable.HashMap[FriendlyUnitInfo, Int]

  private def joined(a: Pixel, b: Pixel): Boolean = a.walkableTile.groundPixels(b.walkableTile) < 32 * 1000

  /** Who has stood far from the new town for ten seconds, though by the map he could walk: people set down in a nook of
    * Brood War Terran mission 6 never come out.
    */
  private val stood = new mutable.HashMap[FriendlyUnitInfo, (Tile, Int)]
  private def stuck(u: FriendlyUnitInfo, goal: Pixel): Boolean =
    u.unitClass.isWorker && { // Not the army, which stands guard out there
      if (!stood.get(u).exists(_._1.tileDistanceFast(u.tile) < 4)) stood(u) = (u.tile, With.frame)
      With.framesSince(stood(u)._2) > 240 && u.pixelDistanceCenter(goal) > 32 * 16
    }

  private def halls: Vector[FriendlyUnitInfo] =
    With.units.ours.filter(u => Terran.CommandCenter(u) && u.complete).toVector

  private def mines(b: Base): Boolean = b.mineralsLeft >= 1000

  private def decide(): Unit = {
    val hall = halls.headOption
    val from = hall.map(_.pixel)
    val rich = With.geography.bases.filter(mines)
    // Minerals within a short walk of the town are worth the flight too: the walk back and forth starves it
    val near = from.flatMap(f =>
      Maff.minBy(rich.filter(b =>
        b.owner.isNeutral && b.mineralsLeft >= 4000 && !Economy.held(b) && joined(f, b.townHallArea.center) &&
          b.townHallArea.center.pixelDistance(f) < 32 * 25
      ))(_.townHallArea.center.pixelDistance(f))
    )
    // The mission hands the town over in the air: it lands at the nearest minerals, once nobody else lives there
    if (hall.isDefined && halls.forall(_.flying)) {
      val next = Maff.minBy(rich)(_.townHallArea.center.pixelDistance(from.get))
      Campaign.landingBlocked = next.flatMap(b =>
        With.units.enemy.find(u =>
          u.unitClass.isTownHall && u.alive && u.likelyStillThere &&
            u.pixelDistanceCenter(b.townHallArea.center) < 32 * 8
        )
      ).map(_.pixel)
      site = next.filterNot(_ => Campaign.landingBlocked.isDefined)
      site.foreach(b =>
        With.logger.debug(f"CAMPAIGN relocation: the town is in the air and lands at ${b.townHallTile}")
      )
    } else if (
      halls.size == 1 && near.isDefined &&
      !rich.exists(_.townHallArea.center.pixelDistance(from.get) < 32 * 8)
    ) {
      site = near
      With.logger.debug(
        f"CAMPAIGN relocation: nothing to mine here, the Command Center flies to ${near.get.townHallTile}"
      )
    } else if (
      from.isEmpty && !With.units.ours.exists(_.unitClass.isBuilding)
    ) {} // Nothing has been handed over yet
    else if (
      from.isEmpty || !With.units.existsOurs(Terran.Dropship) ||
      halls.exists(h => rich.exists(_.townHallArea.center.pixelDistance(h.pixel) < 32 * 10)) ||
      rich.exists(b => joined(from.get, b.townHallArea.center))
    ) over = true
    else {
      site = Maff.minBy(
        rich.filter(b => b.owner.isNeutral && b.mineralsLeft >= 4000 && !Economy.held(b))
      )(_.townHallArea.center.pixelDistance(from.get))
      over = site.isEmpty
      With.logger.debug("CAMPAIGN relocation: nothing to mine here and no way out on foot; " +
        site.map("the town moves to " + _.townHallTile).getOrElse("and no free base to move to"))
    }
  }

  override def launch(): Unit = if (Campaign.active && With.self.isTerran && !over && With.frame > 48) {
    if (site.isEmpty) {
      val aloft = halls.nonEmpty && halls.forall(_.flying)
      decide()
      if (aloft && !over) Campaign.townAloft = true
    }
    if (Campaign.townAloft && !halls.exists(_.flying)) Campaign.townAloft = false
    site.foreach(move)
  }

  private def move(b: Base): Unit = {
    Campaign.moved = true
    val goal    = b.townHallArea.center
    val landing = goal.project(Maff.centroid(b.minerals.map(_.pixel)), -32 * 6).walkableTile.center
    val all     = halls
    val first   = Maff.minBy(all)(h => (if (spots.contains(h)) 0 else 1, h.pixelDistanceCenter(goal)))
    first.foreach(spots.getOrElseUpdate(_, b.townHallTile))
    // Whoever stands on the site stops the landing, and an army gathers right there: so make them step aside
    first.filter(h => h.flying && h.pixelDistanceCenter(goal) < 32 * 8).foreach(h => {
      val area = new TileRectangle(b.townHallTile, 4, 3).expand(1, 1)
      With.units.ours.filter(u =>
        !u.flying && !u.unitClass.isBuilding && u.canMove && area.contains(u.tile)
      ).foreach(u =>
        if (With.framesSince(aside.getOrElse(u, -1000)) > 24) {
          aside(u) = With.frame
          u.bwapiUnit.move(goal.project(u.pixel, 32 * 7).walkableTile.center.bwapi)
        }
      )
      if (With.frame % 240 == 0)
        With.logger.debug(f"CAMPAIGN relocation: above the site, free ${free(h, b.townHallTile)}, on it " +
          With.units.all.filter(u =>
            u != h && !u.flying && area.contains(u.tile)
          ).map(_.toString).take(4).mkString(", "))
    })
    val settled = first.exists(h => !h.flying && h.pixelDistanceCenter(goal) < 32 * 2)
    Campaign.movingTo = Some(landing).filterNot(_ => settled)
    // Without a town everybody is "desperate" and charges the nearest enemy, the hero too: they walk to the new site
    // instead
    val walking = if (settled) Vector.empty
    else With.units.ours.filter(u =>
      u.complete && !u.flying && !u.unitClass.isBuilding && !u.loaded && u.canMove && joined(u.pixel, goal)
    ).toVector
    // The others follow once there is a town to land in, one after another so that no two choose the same place
    val others = With.units.ours.filter(u =>
      u.complete && u.unitClass.isFlyingBuilding && !first.contains(u) && (u.flying || !joined(u.pixel, goal))
    ).toVector.sortBy(u => (!Terran.Barracks(u), !Terran.CommandCenter(u), u.id))
    val ships   = With.units.ours.filter(u => Terran.Dropship(u) && u.complete).toVector.sortBy(_.id)
    val waiting = With.units.ours.filter(u =>
      u.complete && !u.flying && !u.unitClass.isBuilding && !u.loaded && u.canMove &&
        (!joined(u.pixel, goal) || settled && stuck(u, goal))
    ).toVector.sortBy(u => (!Terran.SCV(u), !Terran.Marine(u), u.id))
    val aboard = ships.flatMap(_.loadedUnits)
    Campaign.ferrying = waiting.nonEmpty || aboard.nonEmpty
    if (settled && others.isEmpty && waiting.isEmpty && aboard.isEmpty) {
      over = true
      lock.release()
      With.logger.debug("CAMPAIGN relocation: done")
      return
    }
    seats.filter(s =>
      !s._1.alive || !s._2.alive || joined(s._1.pixel, goal) && !s._1.loaded && !stuck(s._1, goal)
    ).keys.toVector.foreach(seats.remove)
    // Seats only while the Dropship is on this side
    ships.filter(d => d.pixelDistanceCenter(goal) > 32 * 12 || d.loadedUnits.isEmpty).foreach(d =>
      waiting.filterNot(seats.contains).foreach(u =>
        if (
          seats.filter(_._2 == d).keys.toVector.map(_.unitClass.spaceRequired).sum +
            u.unitClass.spaceRequired <= 8 && d.loadedUnits.forall(l => seats.get(l).contains(d))
        ) seats(u) = d
      )
    )
    val mine = first.filterNot(_ => settled).toSet ++ (if (settled) others else Vector.empty) ++ ships ++
      waiting ++ walking
    lock.setMatcher({ case u: FriendlyUnitInfo => mine.contains(u); case _ => false }).acquire()
    def order(u: FriendlyUnitInfo, every: Int, due: => Boolean, command: => Unit): Unit =
      if (lock.units.contains(u)) u.intend(this).setCanFight(false).setAction(new Once(due, every, command))
    def fly(u: FriendlyUnitInfo, to: Tile): Unit =
      if (!u.flying) order(
        u,
        48,
        !u.bwapiUnit.isTraining || With.framesSince(asked.getOrElse(u, 0)) > 24 * 20,
        u.bwapiUnit.lift()
      )
      else order(
        u,
        72,
        u.bwapiUnit.getOrder != Order.BuildingLand,
        if (!u.bwapiUnit.land(to.bwapi)) u.bwapiUnit.move(to.center.bwapi)
      )
    walking.foreach(u =>
      order(u, 48, u.pixelDistanceCenter(landing) > 32 * 3, u.bwapiUnit.move(landing.bwapi))
    )
    if (!settled) first.foreach(h => fly(h, spots(h)))
    else others.zipWithIndex.foreach { case (u, i) =>
      if (i == 0) {
        if (!spots.get(u).exists(free(u, _))) {
          spots.remove(u)
          // A second Command Center is a second base, with a geyser if there is one
          val next = if (Terran.CommandCenter(u)) Maff.minBy(With.geography.bases.filter(c =>
            c != b && c.owner.isNeutral && c.mineralsLeft >= 3000 && !Economy.held(c) &&
              joined(c.townHallArea.center, goal) && free(u, c.townHallTile)
          ))(c => (c.gasLeft <= 0, c.townHallArea.center.pixelDistance(goal)))
          else None
          next.map(_.townHallTile).orElse(place(u, b)).foreach(spots(u) = _)
        }
        spots.get(u).foreach(fly(u, _))
      } else order(u, 72, true, if (u.flying) u.bwapiUnit.move(landing.bwapi))
    }
    ships.foreach(d => {
      val mates = seats.filter(_._2 == d).keys.toVector
      val late  = mates.filterNot(_.loaded)
      if (d.loadedUnits.nonEmpty && late.isEmpty) {
        if (d.pixelDistanceCenter(landing) > 32 * 3) order(d, 24, true, d.bwapiUnit.move(landing.bwapi))
        else order(
          d,
          24,
          d.bwapiUnit.getOrder != Order.Unload && d.bwapiUnit.getOrder != Order.MoveUnload,
          d.bwapiUnit.unloadAll(landing.bwapi)
        )
      } else if (late.nonEmpty)
        order(
          d,
          24,
          true, {
            val u = late.minBy(_.pixelDistanceCenter(d))
            d.bwapiUnit.load(u.bwapiUnit)
          }
        )
      else order(d, 48, d.pixelDistanceCenter(landing) > 32 * 5, d.bwapiUnit.move(landing.bwapi))
    })
    waiting.foreach(u => order(u, 48, seats.contains(u), u.bwapiUnit.rightClick(seats(u).bwapiUnit)))
    if (With.framesSince(told) > 24 * 10) {
      told = With.frame
      With.logger.debug(f"CAMPAIGN relocation: hall ${first.map(h =>
          h.tileTopLeft + (if (h.flying) " in the air" else " on the ground")
        ).getOrElse("lost")}, ${waiting.size} wait, ${aboard.size} aboard, buildings to move " + others.map(
        o => o.unitClass + " " + o.tileTopLeft + " to " + spots.get(o).getOrElse("no place")
      ).mkString(", ") + "; ships " + ships.map(d =>
        d.tile + " " + d.bwapiUnit.getOrder + " " + d.loadedUnits.size + " of " + seats.count(_._2 == d) +
          (if (lock.units.contains(d)) "" else " not ours to lead")
      ).mkString(", ") + f" to ${landing.tile}")
    }
  }

  /** Room for an add-on too. */
  private def free(u: FriendlyUnitInfo, t: Tile): Boolean = {
    val w     = u.unitClass.tileWidth
    val h     = u.unitClass.tileHeight
    val addon = u.isAny(Terran.Factory, Terran.Starport, Terran.ScienceFacility, Terran.CommandCenter)
    t.valid && t.add(w + 2, h).valid &&
    With.game.canBuildHere(t.bwapi, u.unitClass.bwapiType, u.bwapiUnit, false) &&
    (!addon || (for (x <- 0 to 1; y <- 1 to 2) yield t.add(w + x, h - y)).forall(a =>
      With.game.isBuildable(a.bwapi, true)
    ))
  }

  private def place(u: FriendlyUnitInfo, b: Base): Option[Tile] = {
    val w                        = u.unitClass.tileWidth + 2
    val h                        = u.unitClass.tileHeight
    val from                     = b.townHallTile
    def mining(t: Tile): Boolean = b.townHallArea.contains(t) || b.harvestingArea.contains(t)
    (for (r <- 5 to 22; x <- -r to r; y <- -r to r if Math.max(Math.abs(x), Math.abs(y)) == r)
      yield from.add(x, y)).view
      .filter(t => t.valid && t.add(w, h).valid && free(u, t))
      .filter(t => joined(t.center, b.townHallArea.center))
      // A way round every building
      .find(t =>
        new TileRectangle(t.subtract(1, 1), w + 2, h + 2).tiles.forall(a =>
          a.valid && !mining(a) && With.game.isBuildable(a.bwapi, true)
        )
      )
  }

  private class Once(due: => Boolean, every: Int, command: => Unit) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit =
      if (With.framesSince(asked.getOrElseUpdate(u, -1000)) > every && due) {
        asked(u) = With.frame
        command
      }
  }
}
