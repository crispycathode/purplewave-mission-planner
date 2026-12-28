package Campaign

import Information.Geography.Types.Base
import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import Mathematics.Shapes.Pylons
import Placement.Architecture.ArchitecturalAssessment
import ProxyBwapi.Races.{Protoss, Terran, Zerg}
import ProxyBwapi.UnitClasses.UnitClass
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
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

  /** Of those, Missile Turrets: they do nothing to a Drone on foot, so they do not close a site. */
  private var turrets, bunkers = Set.empty[Tile]

  /** When a worker last died on the way to a base. */
  private val lost = new mutable.HashMap[Base, Int]

  /** What open() answered last for a base, and when. */
  private val opened = new mutable.HashMap[Base, (Int, Boolean)]

  /** Buildings of ours put where no layout planned them. They count for whoever asked for them, whatever labels were
    * asked for.
    */
  val improvised = new mutable.HashSet[Tile]

  /** Where the first base goes, whoever stands about there: "first" in the plan, a tile. For missions that begin
    * without a base.
    */
  var first: Option[Tile] = None

  /** "seize" in the plan, a tile: the army clears this place for the first base, and no worker leaves for any other or
    * joins the fight.
    */
  var seize: Option[Tile]                 = None
  private def seized(base: Base): Boolean =
    seize.exists(tile => base.townHallTile.pixelDistance(tile) < 32 * 8)

  def holdWorkers: Boolean = seize.isDefined && !With.units.ours.exists(_.unitClass.isTownHall) &&
    !With.geography.bases.exists(base => seized(base) && open(base))

  /** Before each game.
    *
    * @param brief what the map tells (tools/maps/brief.py), or null if this game is no mission
    */
  def reset(brief: Json): Unit = {
    first = None
    seize = None
    enemyPlaces = Option(brief)
      .flatMap(json => Option(json.at("enemyBuildings")))
      .map(_.asJsonList.asScala
        .map(building => Tile(building.at("tile").at(0).asInteger, building.at("tile").at(1).asInteger))
        .toVector)
      .getOrElse(Vector.empty)

    def kind(unit: bwapi.UnitType): Set[Tile] = Option(brief)
      .flatMap(json => Option(json.at("enemyBuildings")))
      .map(_.asJsonList.asScala
        .filter(building => building.at("unit").isNumber && building.at("unit").asInteger.intValue == unit.id)
        .map(building => Tile(building.at("tile").at(0).asInteger, building.at("tile").at(1).asInteger))
        .toSet)
      .getOrElse(Set.empty)
    turrets = kind(bwapi.UnitType.Terran_Missile_Turret)
    bunkers = kind(bwapi.UnitType.Terran_Bunker)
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

  /** The mission put enemy buildings there and we have not seen them gone. */
  def held(base: Base): Boolean =
    enemyPlaces.exists(_.center.pixelDistance(base.townHallArea.center) < 32 * 8)

  /** Where one stands to build its town hall. Its heart can lie in a pocket behind the minerals, with no way in or out,
    * and then a rich site next to our base would count as an island.
    */
  def foot(base: Base): Tile = base.townHallArea.center.tile.walkableTile

  /** The site our army has cleared and stands at: the builder goes there and nowhere else. */
  var guarded: Option[Base] = None

  /** No Bunker of the enemy beside it: such a site is never open, whoever stands there. */
  def settleable(base: Base): Boolean =
    !enemyPlaces.exists(tile =>
      bunkers(tile) && tile.center.pixelDistance(base.townHallArea.center) < 32 * 12
    )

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
      // A Sunken Colony reaches seven tiles. One man seen there a while ago must not keep a conquered base from being
      // settled
      val now = if (first.isDefined && With.geography.ourBases.isEmpty)
        base.townHallTile.pixelDistance(first.get) < 32 * 8
      else (
        (seize.isEmpty || With.geography.ourBases.nonEmpty || seized(base))
        && !(lost.get(base).exists(With.framesSince(_) < 24 * 300) &&
          (With.self.isProtoss || With.units.ours.count(unit =>
            unit.canAttack && !unit.unitClass.isWorker && !unit.unitClass.isBuilding &&
              unit.pixelDistanceCenter(hall) < 32 * 12
          ) < 8 /* our army stands there now */ ))
        && foot(base).groundPixels(With.geography.home.walkableTile) < 32 * 1000
        && Campaign.sameGround(foot(base), With.geography.home.walkableTile)
        && (With.self.isZerg ||
          !base.townHallArea.tiles.exists(_.creep)) // It stays a while after its Hatchery
        && !enemyPlaces.exists(tile =>
          tile.center.pixelDistance(hall) <
            32 *
            (if (With.self.isZerg && turrets(tile)) 4 else if (With.self.isZerg && bunkers(tile)) 12 else 8)
        ) // A Hatchery beside two Bunkers costs far more than the base is worth
        && !With.units.enemy.exists(unit =>
          !unit.flying && unit.likelyStillThere && (
            if (IsBuilding(unit)) unit.pixelDistanceCenter(hall) <
              32 * (if (With.self.isZerg && Terran.MissileTurret(unit)) 4 else 8)
            else unit.canAttackGround && unit.pixelDistanceCenter(hall) < 32 * 11 &&
            (With.self.isProtoss || With.framesSince(unit.lastSeen) < 24 * 40)
          )
        )
      )
      opened(base) = (With.frame, now)
      now
    })
  }

  /** A mark on the ground counts as a building of whoever owns it, and nobody can destroy it: an army must not wait for
    * that.
    */
  def beacon(u: UnitInfo): Boolean = u.unitClass.toString.contains("Beacon")

  /** Whether the enemy's building that the mission put on this tile has not been seen gone. */
  def stands(t: Tile): Boolean = {
    if (
      t.visible && !With.units.enemy.exists(u =>
        IsBuilding(u) && !beacon(u) && u.likelyStillThere && u.pixelDistanceCenter(t.center) < 32 * 4
      )
    ) enemyPlaces = enemyPlaces.filterNot(_ == t)
    enemyPlaces.contains(t)
  }

  private var toldSites = -10000

  /** Once a minute while we want a base and there is no site: what is in the way of the nearest ones. */
  def explainSites(): Unit = if (With.framesSince(toldSites) > 24 * 60) {
    toldSites = With.frame
    val ours = With.geography.ourBases.map(foot)

    def distance(base: Base): Double =
      if (ours.isEmpty) 0 else ours.map(foot(base).groundPixels(_)).min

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

  /** Zerg layouts put buildings between the town hall and its minerals, where our own Drones keep the place taken;
    * and a base with nothing to mine has no Drones, so that one has to walk there. Neither is a place to build,
    * unless it was asked for.
    */
  def outOfTheWay(tile: Tile, building: UnitClass, asked: Seq[Base]): Boolean =
    !Campaign.active || !With.self.isZerg || {
      val base      = tile.base.orElse(Maff.minBy(With.geography.ourBases)(_.heart.tileDistanceFast(tile)))
      lazy val area = new TileRectangle(tile, building.tileWidth, building.tileHeight)
      (asked.nonEmpty || !base.exists(barren.contains)) &&
      (building == Zerg.CreepColony || !base.exists(_.harvestingArea.intersects(area)))
    }

  /** Where on a route most of them are: they may join it half way. */
  def nearestOn(route: Vector[Tile], who: Seq[FriendlyUnitInfo]): Int = {
    val at = who.sortBy(_.id).apply(who.size / 2).pixel
    route.indices.minBy(i => at.pixelDistance(route(i).center))
  }

  /** Our bases with nothing to mine, as missions give us for outposts. None if there are no others, and never for
    * Protoss, whose plans are made for play without this.
    */
  def barren: Vector[Base] = if (With.self.isProtoss) Vector.empty
  else {
    val (rich, bare) = With.geography.ourBases.filter(_.townHall.isDefined).partition(_.mineralsLeft > 0)
    if (rich.isEmpty) Vector.empty else bare
  }

  /** Whether the town hall nearest to this larva has minerals to mine. */
  def atMine(larva: UnitInfo): Boolean = {
    val bare = barren
    bare.isEmpty ||
    !Maff
      .minBy(With.geography.ourBases.filter(_.townHall.isDefined))(_.townHall.get.pixelDistanceCenter(larva))
      .exists(bare.contains)
  }

  /** The nearest to a base of ours first. A walk across the whole map is for when a big army has made it safe. */
  def nearestFirst(sites: Vector[Base]): Vector[Base] = {
    // The first base of another race goes where the workers are
    val ours =
      if (With.self.isProtoss || With.geography.ourBases.nonEmpty)
        With.geography.ourBases.map(foot)
      else With.units.ours.filter(_.unitClass.isWorker).map(_.pixel.walkableTile).toVector

    def distance(base: Base): Double =
      if (ours.isEmpty) 0 else ours.map(foot(base).groundPixels(_)).min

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
