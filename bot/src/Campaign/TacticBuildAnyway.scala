package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Tile, TileRectangle}
import Micro.Actions.Action
import ProxyBwapi.Races.{Protoss, Zerg}
import ProxyBwapi.UnitClasses.UnitClass
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Production.ProduceBuilding
import Tactic.Tactics.Tactic

import scala.collection.mutable

/** A building that should be started now, with the money in hand, and is not started for 15 seconds (colonies 4), is
  * built by the simplest means: a worker, a place that the game itself calls legal, and one command.
  *
  * The usual way waits for ever when its worker or its place is no good. This runs after Produce, so its orders replace
  * those of the worker that failed.
  */
class TacticBuildAnyway extends Tactic {

  /** One building that we build ourselves.
    *
    * @param count how many of them we had when the worker set out
    * @param at    the frame when it set out
    */
  private case class Job(building: UnitClass, tile: Tile, worker: FriendlyUnitInfo, count: Int, at: Int)

  /** How many we had, and since when we want one more. */
  private val since = new mutable.HashMap[UnitClass, (Int, Int)]

  /** Places where it did not work, and when. */
  private val bad = new mutable.HashMap[Tile, Int]

  private var job: Option[Job] = None

  /** When each worker last got its order. */
  private val given = new mutable.HashMap[FriendlyUnitInfo, Int]

  private def have(building: UnitClass): Int = With.units.ours.count(building(_))

  override def units: Seq[FriendlyUnitInfo] = job.map(_.worker).toSeq

  override def launch(): Unit = if (Campaign.active && !With.self.isTerran) {
    job.foreach(now =>
      if (have(now.building) > now.count) {
        With.logger.debug(f"CAMPAIGN built anyway: ${now.building} at ${now.tile}")
        since -= now.building
        job = None
      } else if (
        !now.worker.alive || With.framesSince(now.at) >
          24 * (if (With.self.isZerg && now.worker.tile.tileDistanceFast(now.tile) < 5) 8 else 20)
      ) {
        bad(now.tile) = With.frame
        job = None
      }
    )

    val overdue = With.tactics.produce.queue.view
      .collect { case production: ProduceBuilding => production }
      .filter(production =>
        (production.trainee.isEmpty || With.self.isZerg && !production.hasSpent)
          && production.expectedFrames <= 24
          && !production.buildingClass.isTownHall
          && !production.buildingClass.isGas
      )
      .toVector
    val classes = overdue.map(_.buildingClass).distinct
    since.keys.toVector.filterNot(classes.contains).foreach(since -= _)
    classes.foreach(building => {
      val count = have(building)
      if (
        With.self.minerals < building.mineralPrice
        || With.self.gas < building.gasPrice
        || !since.get(building).exists(_._1 == count)
      ) since(building) = (count, With.frame)
    })

    if (job.isEmpty && With.frame % 8 < 4)
      overdue
        .find(production =>
          since.get(production.buildingClass).exists { case (_, frame) =>
            With.framesSince(frame) > 24 *
              (if (production.buildingClass == Zerg.CreepColony) 4
               else if (With.self.isZerg && production.desiredTile.isEmpty) 5
               else 15)
          }
        )
        .foreach(takeOver)
    job.foreach(now =>
      now.worker.intend(this).setCanFight(false).setAction(new Go(now.building, now.tile))
    )
  }

  private def takeOver(production: ProduceBuilding): Unit = {
    val building = production.buildingClass
    val where    = production.placementQuery.requirements.base
    val halls    = With.geography.ourBases
      .filter(base =>
        base.townHall.exists(hall => hall.openForBusiness && hall.unitClass.isTownHall)
          && (where.isEmpty || where.contains(base))
      )
      // The first of the list may be at the other end of the map
      .sortBy(base =>
        (
          where.isEmpty && Economy.barren.contains(base),
          if (With.self.isProtoss) 0.0
          else production.builder.map(_.pixelDistanceCenter(base.heart.center)).getOrElse(0.0)
        )
      )
    // Near the builder, unless it has gone astray
    val from = production.builder
      .map(_.tile)
      .filter(tile => halls.exists(_.heart.tileDistanceFast(tile) < 24))
      .orElse(halls.headOption.map(_.heart))
    val worker = from.flatMap(near =>
      production.builder
        .filter(unit => With.self.isProtoss || unit.pixelDistanceCenter(near.center) < 32 * 30)
        .orElse(Maff.minBy(With.units.ours.filter(unit =>
          With.self.workerClass(unit) && unit.complete && !unit.loaded
        ))(_.pixelDistanceCenter(near.center)))
    )
    for (unit <- worker; hall <- halls.headOption.map(_.heart)) {
      val spot = place(building, hall, unit)
      explain(production, spot, unit)
      since(building) = (have(building), With.frame)
      if (where.nonEmpty) Economy.improvised ++= spot
      spot.foreach(tile => job = Some(Job(building, tile, unit, have(building), With.frame)))
    }

    // The founder of a base walks straight there: the usual careful way can leave him standing half way for minutes
    if (With.self.isZerg) With.tactics.produce.queue.view
      .collect {
        case production: ProduceBuilding if production.buildingClass.isTownHall && !production.hasSpent =>
          production
      }
      .foreach(production =>
        for (
          unit <- production.builder;
          tile <- production.foundation.map(_.tile);
          if unit.alive && unit.unitClass.isWorker &&
            !unit.tile.base.exists(base =>
              base.owner.isUs && base.townHallTile.tileDistanceFast(tile) < 24
            ) &&
            unit.pixelDistanceCenter(tile.center) > 32 * 3
        ) {
          if (With.frame % 240 < 6) With.logger.debug(
            f"CAMPAIGN founder at ${unit.tile} for $tile, ${unit.order}, ${unit.agent.lastAction}, frames asleep ${unit.sleepUntil -
                With.frame}"
          )
          unit.intend(this).setCanFight(false).setCanFlee(false)
            .setAction(new Go(production.buildingClass, tile))
        }
      )
  }

  /** Logs what may have been wrong with the usual way, and what we do now. */
  private def explain(production: ProduceBuilding, spot: Option[Tile], worker: FriendlyUnitInfo): Unit = {
    val building = production.buildingClass
    val planned  = production.desiredTile
    val builder  = production.builder.map(unit =>
      f"${unit.pixel} ${unit.order}, asleep for ${unit.sleepUntil - With.frame}"
    )
    val legal = planned.map(tile =>
      With.game.canBuildHere(tile.bwapi, building.bwapiType, production.builder.getOrElse(worker).bwapiUnit)
    )
    val there = planned.map(tile =>
      new TileRectangle(tile, building.tileWidth, building.tileHeight).tiles
        .flatMap(_.units)
        .distinct
        .map(_.unitClass)
        .mkString(" ")
    )
    With.logger.debug(
      f"CAMPAIGN $building overdue: planned at $planned, builder $builder, legal $legal, there $there; " +
        f"now at $spot by ${worker.tile}"
    )
  }

  /** The nearest place that will do: in rings around the town hall, or around each Pylon for what needs power. */
  private def place(building: UnitClass, hall: Tile, worker: FriendlyUnitInfo): Option[Tile] = {
    val width  = building.tileWidth
    val height = building.tileHeight

    def mining(tile: Tile): Boolean =
      tile.base.exists(base => base.townHallArea.contains(tile) || base.resourcePathTiles.contains(tile))

    // Power spreads from the Pylons, which may stand away from the town hall
    val centres =
      if (building.requiresPsi) With.units.ours
        .filter(pylon => Protoss.Pylon(pylon) && pylon.complete)
        .map(_.tileTopLeft)
        .toVector
        .sortBy(_.tileDistanceFast(hall))
      else Vector(hall)

    def spot(strict: Boolean): Option[Tile] = centres.view
      .flatMap(centre =>
        (for (
          ring <- 2 to (if (building.requiresPsi) 7 else 16);
          x    <- -ring to ring;
          y    <- -ring to ring if Math.max(Math.abs(x), Math.abs(y)) == ring
        ) yield centre.add(x, y))
      )
      .filter(tile =>
        tile.valid
          && tile.add(width, height).valid
          && !bad.get(tile).exists(With.framesSince(_) < 24 * 120)
      )
      .filter(tile => With.game.canBuildHere(tile.bwapi, building.bwapiType, worker.bwapiUnit))
      .find(tile =>
        !new TileRectangle(tile, width, height).tiles.exists(mining)
          && !(strict && WayOut.shutsIn(tile, building, most = 12))
      )

    // Without a Pylon nothing goes on, so that one may stand anywhere
    spot(strict = true).orElse(if (building == Protoss.Pylon) spot(strict = false) else None)
  }

  private class Go(building: UnitClass, tile: Tile) extends Action {
    override protected def perform(worker: FriendlyUnitInfo): Unit =
      if (With.framesSince(given.getOrElse(worker, -1000)) > 24) {
        given(worker) = With.frame
        if (!worker.bwapiUnit.build(building.bwapiType, tile.bwapi))
          worker.bwapiUnit.move(tile.center.bwapi)
      }
  }
}
