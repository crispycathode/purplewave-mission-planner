package Campaign

import Information.Geography.Types.Base
import Lifecycle.With
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import Mathematics.Shapes.Pylons
import Placement.Architecture.ArchitecturalAssessment
import ProxyBwapi.Races.{Protoss, Terran}
import ProxyBwapi.UnitClasses.UnitClass
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Utilities.UnitFilters.{IsBuilding, IsWarrior}
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** What missions need of PurpleWave's economy that ladder games do not: sites for new bases with the mission's
  * enemies about, room under Pylons on ground that is half built already, supply asked for in time, and a use for
  * spare gas.
  */
object Economy {

  /** Where the map put enemy buildings, without those that we have seen gone. */
  private var enemyPlaces = Vector.empty[Tile]

  /** When a worker last died on the way to a base. */
  private val lost = new mutable.HashMap[Base, Int]

  /** What open() answered last for a base, and when. */
  private val opened = new mutable.HashMap[Base, (Int, Boolean)]

  /** Buildings of ours put where no layout planned them. They count for whoever asked for them, whatever labels were
    * asked for.
    */
  val improvised = new mutable.HashSet[Tile]

  /** Before each game.
    *
    * @param brief what the map tells (tools/maps/brief.py), or null if this game is no mission
    */
  def reset(brief: Json): Unit = {
    enemyPlaces = Option(brief)
      .flatMap(json => Option(json.at("enemyBuildings")))
      .map(_.asJsonList.asScala
        .map(building => Tile(building.at("tile").at(0).asInteger, building.at("tile").at(1).asInteger))
        .toVector)
      .getOrElse(Vector.empty)
    Seq(lost, opened).foreach(_.clear())
    improvised.clear()
    templar.clear()
    noRoomAt = -10000
    soughtAt = -10000
    spot = None
  }

  /////////////////////
  // Sites for bases //
  /////////////////////

  /** A worker sent there to build or to mine did not live. Nobody else goes for five minutes. */
  def workerLost(base: Base): Unit =
    if (Campaign.active && !lost.get(base).exists(With.framesSince(_) < 24 * 5)) {
      lost(base) = With.frame
      opened.remove(base)
      With.logger.debug(
        f"CAMPAIGN worker lost on the way to ${base.townHallTile}: nobody goes there for a while"
      )
    }

  /** Whether a lone worker may go there: a way on foot, no enemy known to be there, and none that the mission put
    * there and we have not seen gone.
    */
  def open(base: Base): Boolean = {
    val known = opened.get(base).filter { case (frame, _) => With.framesSince(frame) < 48 }
    known.map(_._2).getOrElse({
      val hall = base.townHallArea.center
      enemyPlaces = enemyPlaces.filterNot(place =>
        place.visible && !With.units.enemy.exists(unit =>
          IsBuilding(unit) && unit.likelyStillThere && unit.pixelDistanceCenter(place.center) < 32 * 4
        )
      )
      val now = (
        !lost.get(base).exists(With.framesSince(_) < 24 * 300)
          && base.heart.walkableTile.groundPixels(With.geography.home.walkableTile) < 32 * 1000
          && !base.townHallArea.tiles.exists(_.creep) // It stays a while after its Hatchery
          && !enemyPlaces.exists(_.center.pixelDistance(hall) < 32 * 8)
          // A Sunken Colony reaches seven tiles
          && !With.units.enemy.exists(unit =>
            !unit.flying && unit.likelyStillThere && (
              if (IsBuilding(unit)) unit.pixelDistanceCenter(hall) < 32 * 8
              else unit.canAttackGround && unit.pixelDistanceCenter(hall) < 32 * 11
            )
          )
      )
      opened(base) = (With.frame, now)
      now
    })
  }

  private var toldSites = -10000

  /** Once a minute while we want a base and there is no site: what is in the way of the nearest ones. */
  def explainSites(): Unit = if (With.framesSince(toldSites) > 24 * 60) {
    toldSites = With.frame
    val ours = With.geography.ourBases.map(_.heart.walkableTile)

    def distance(base: Base): Double =
      if (ours.isEmpty) 0 else ours.map(base.heart.walkableTile.groundPixels(_)).min

    def enemiesNear(hall: Pixel): String =
      With.units.enemy
        .filter(unit =>
          !unit.flying && unit.likelyStillThere && unit.pixelDistanceCenter(hall) < 32 * 11
        )
        .map(_.unitClass.toString)
        .groupBy(identity)
        .map { case (name, units) => name + " " + units.size }
        .mkString(" ")

    val nearest = With.geography.bases
      .filter(base => !base.owner.isUs && base.mineralsLeft >= 4000)
      .map(base => (base, distance(base)))
      .filter(_._2 < 32 * 1000)
      .sortBy(_._2)
      .take(3)
    val reasons = nearest.map { case (base, far) =>
      val hall = base.townHallArea.center
      f"${base.townHallTile} ${base.mineralsLeft}m ${far / 32}%.0f tiles away" +
        (if (base.owner.isNeutral) "" else ", taken") +
        (if (lost.get(base).exists(With.framesSince(_) < 24 * 300)) ", a worker died" else "") +
        (if (base.townHallArea.tiles.exists(_.creep)) ", creep" else "") +
        f", places ${enemyPlaces.count(_.center.pixelDistance(hall) < 32 * 8)}" +
        f", enemies ${enemiesNear(hall)}"
    }
    With.logger.debug("CAMPAIGN wants a base and has no site: " + reasons.mkString("; "))
  }

  /** The nearest to a base of ours first. A walk across the whole map is for when a big army has made it safe. */
  def nearestFirst(sites: Vector[Base]): Vector[Base] = {
    val ours = With.geography.ourBases.map(_.heart.walkableTile)

    def distance(base: Base): Double =
      if (ours.isEmpty) 0 else ours.map(base.heart.walkableTile.groundPixels(_)).min

    // Nor is there a choice when all we have is running dry: without minerals the army never grows big
    val anyDistance = (
      With.units.ours.count(IsWarrior(_)) > 35
        || With.geography.ourMiningBases.forall(_.mineralsLeft < 4000)
    )
    val most = if (anyDistance) 32 * 1000 else 32 * 96
    sites
      .map(base => (base, distance(base)))
      .filter(_._2 < most)
      .sortBy { case (base, far) => (base.mineralsLeft == 0, far) }
      .map(_._1)
  }

  ////////////
  // Supply //
  ////////////

  /** How many Pylons to start now, so that the supply they give is there when what we can make and pay for in the
    * meantime needs it.
    */
  def pylonsDue: Int = if (!Campaign.active || !With.self.isProtoss) 0
  else {
    val ahead = 550.0 // Frames: a Pylon and the way there
    val ours  = With.units.ours.filter(_.unitClass.race == With.self.raceCurrent).toVector
    val halls = ours.count(unit => unit.unitClass.isTownHall && unit.complete)
    val room  = ours
      .filter(unit => unit.complete || unit.remainingCompletionFrames < ahead)
      .map(_.unitClass.supplyProvided400)
      .sum

    // Supply is counted as the game does inside: a Zealot is 4, a Probe 2
    val makes = ours.count(unit =>
      unit.complete
        && unit.powered
        && unit.isAny(Protoss.Gateway, Protoss.RoboticsFacility, Protoss.Stargate)
    ) * 4 * ahead / 700 + halls * 2 * ahead / 300
    val pays   = (With.self.minerals + With.accounting.ourIncomePerFrameMinerals * ahead) / 25
    val needed = Math.min(400, With.self.supplyUsed400 + Math.min(makes, pays))
    if (halls == 0 || room >= 400) 0
    else Math.max(0, Math.min(3, Math.ceil((needed - room) / Protoss.Pylon.supplyProvided400).toInt))
  }

  ///////////////////
  // Room to build //
  ///////////////////

  private var noRoomAt           = -10000
  private var soughtAt           = -10000
  private var spot: Option[Tile] = None

  /** Something that needs power found no place. */
  def noRoom(): Unit = noRoomAt = With.frame

  def roomShort: Boolean = Campaign.active && With.framesSince(noRoomAt) < 120

  private def free(tile: Tile, building: UnitClass): Boolean = (
    With.architecture.assess(tile, building) == ArchitecturalAssessment.Accepted
      && With.groundskeeper.isFree(tile, building.tileWidth, building.tileHeight)
  )

  private def mining(tile: Tile): Boolean =
    tile.base.exists(base => base.townHallArea.contains(tile) || base.resourcePathTiles.contains(tile))

  /** Terrain and neighbours alone, whatever the power: an Engineering Bay is as large as a Gateway and needs none. */
  private def fits(tile: Tile): Boolean = free(tile, Terran.EngineeringBay)

  /** Where a Pylon gives power to the most places for Gateways, if we are short of those. Most layouts are planned for
    * an empty base; the Pylons a mission gives us, and those for supply alone, can leave every planned place without
    * power.
    */
  def powerSpot: Option[Tile] = if (!Campaign.active) None
  else {
    if (With.framesSince(soughtAt) >= (if (spot.isDefined) 48 else 240)) {
      soughtAt = With.frame
      spot = seek
    }
    spot
  }

  private def seek: Option[Tile] = {
    val halls = With.geography.ourBases
      .filter(_.townHall.exists(_.complete))
      .sortBy(base => !base.isOurMain)

    def near(tile: Tile): Boolean = halls.exists(_.heart.tileDistanceFast(tile) < 28)

    val places = With.placement.get(4, 3).map(_.tile).filter(near).distinct.toVector
    if (halls.isEmpty || places.count(tile => free(tile, Protoss.Gateway)) >= 3) return None

    val dark = places.filter(tile =>
      With.architecture.assess(tile, Protoss.Gateway) == ArchitecturalAssessment.Unpowered && fits(tile)
    )
    val planned = With.placement.get(Protoss.Pylon)
      .map(_.tile)
      .filter(near)
      .distinct
      .filter(free(_, Protoss.Pylon))
      .toVector

    /** How many dark places a Pylon there would give power to. */
    def lights(pylon: Tile): Int =
      dark.count(gateway => Pylons.map3.contains((gateway.x - pylon.x, gateway.y - pylon.y)))

    val best = planned
      .map(pylon => (pylon, Math.min(3, lights(pylon))))
      .filter(_._2 > 0)
      .sortBy { case (pylon, count) => (-count, halls.map(_.heart.tileDistanceFast(pylon)).min) }
      .headOption
      .map(_._1)

    // No layout left: any ground where several Gateways could stand. In rings around our bases, the nearest first
    best.orElse(
      halls.view
        .flatMap(base =>
          (for (
            ring <- 6 to 24 by 2;
            x    <- -ring to ring by 2;
            y    <- -ring to ring by 2 if Math.max(Math.abs(x), Math.abs(y)) == ring
          ) yield base.heart.add(x, y)).view
        )
        .filter(pylon => pylon.valid && free(pylon, Protoss.Pylon) && !mining(pylon))
        .find(pylon =>
          Seq((2, -1), (-4, -1), (-1, 2), (-1, -3), (2, 2), (-4, 2), (2, -4), (-4, -4))
            .count { case (dx, dy) =>
              val gateway = pylon.add(dx, dy)
              gateway.valid &&
              gateway.add(4, 3).valid &&
              fits(gateway) &&
              !new TileRectangle(gateway, 4, 3).tiles.exists(mining)
            } >= 3
        )
    )
  }

  ///////////////
  // Spare gas //
  ///////////////

  /** Gas for which there will be no minerals: Templar cost three times as much gas as minerals, and two of them are an
    * Archon.
    */
  def spareGas: Boolean =
    Campaign.active && With.self.gas > 700 && With.self.gas > 2 * With.self.minerals

  /** Who has been chosen to become an Archon. */
  private val templar = new mutable.HashSet[FriendlyUnitInfo]

  /** Whether this High Templar is to become an Archon: those beyond the first six, who keep their energy for storms.
    * Once chosen they stay so.
    */
  def toMeld(unit: FriendlyUnitInfo): Boolean = {
    if (Campaign.active && With.frame % 24 == 0 && spareGas) {
      val all = With.units.ours.filter(each => Protoss.HighTemplar(each) && each.complete).toVector
      templar --= templar.filter(each => !each.alive || !Protoss.HighTemplar(each))
      templar ++= all.filterNot(templar.contains).sortBy(-_.energy).drop(6)
    }
    templar.contains(unit)
  }
}
