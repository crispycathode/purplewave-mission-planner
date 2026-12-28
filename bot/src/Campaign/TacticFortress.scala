package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import Micro.Actions.Action
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Tactics.Tactic
import bwapi.{Order, UnitType}

/** Photon Cannons in depth round this place, but none in the way of its door. */
case class Fortress(at: Pixel, free: Option[TileRectangle], town: Vector[Tile] = Vector.empty)

/** Blocks of two by two, each a Pylon and three Cannons, with a lane between the blocks. The blocks nearest the middle
  * come first. Every Cannon has several Pylons in reach, so losing one leaves it power. The builders are kept from
  * other work by MissionPlanner.keepOut.
  */
class TacticFortress extends Tactic {
  private val radius                           = 13
  private var jobs: Map[Int, (UnitType, Tile)] = Map.empty
  private var soughtAt                         = -1000

  /** Places that failed. One that somebody stands on looks free to the game until the order is refused, so whoever gets
    * nowhere tries another.
    */
  private val shunned                       = new scala.collection.mutable.HashMap[Tile, Int]
  private val since                         = new scala.collection.mutable.HashMap[Int, (Tile, Int)]
  private val stuck                         = new scala.collection.mutable.HashMap[Int, Int]
  override def units: Seq[FriendlyUnitInfo] = With.blackboard.masons() ++ With.blackboard.aside()
  override def launch(): Unit               = With.blackboard.fortress().foreach(f => {
    val masons = With.blackboard.masons().filter(_.alive)
    With.blackboard.aside().filter(_.alive).foreach(u =>
      u.intend(this).setCanFight(false).setCanFlee(false).setAction(new StepAside(Maff.minBy(
        f.town.map(new TileRectangle(_, 4, 3)) ++ MasonLog.sites
      )(_.center.pixelDistance(u.pixel)).get))
    )
    if (masons.nonEmpty && With.framesSince(soughtAt) >= 24) {
      soughtAt = With.frame
      assign(f, masons.filterNot(With.blackboard.aside().contains))
    }
    masons.filterNot(With.blackboard.aside().contains).foreach(u =>
      u.intend(this).setTerminus(f.at).setCanFight(false).setCanFlee(false).setAction(new Lay(
        f.at,
        jobs.get(u.id)
      ))
    )
  })

  private def assign(f: Fortress, masons: Seq[FriendlyUnitInfo]): Unit = {
    val middle = f.at.tile
    val cells  = (for (i <- -3 to 3; j <- -3 to 3; a <- 0 to 1; b <- 0 to 1)
      yield (middle.add(5 * i + 2 * a, 5 * j + 2 * b), a + b == 0))
      .filter(c =>
        c._1.valid && c._1.tileDistanceFast(middle) <= radius &&
          !f.free.exists(r => new TileRectangle(c._1, 2, 2).tiles.exists(r.contains))
          && !f.town.exists(t =>
            new TileRectangle(c._1, 2, 2).tiles.exists(new TileRectangle(t, 4, 3).expand(1, 1).contains)
          ) // A Pylon of ours may stand on the site
          && !new TileRectangle(c._1, 2, 2).tiles.exists(t =>
            t.base.exists(b => b.townHallArea.contains(t) || b.resourcePathTiles.contains(t))
          )
      )
      .sortBy(_._1.tileDistanceFast(middle))
    def ours(u: UnitType) =
      With.units.ours.count(x => x.unitClass.bwapiType == u && x.pixelDistanceCenter(f.at) < 32 * 16)
    masons.foreach(u =>
      jobs.get(u.id).foreach(j => {
        if (!since.get(u.id).exists(_._1 == j._2)) since(u.id) = (j._2, With.frame)
        if (
          With.framesSince(since(u.id)._2) > 240 && With.self.minerals >= j._1.mineralPrice &&
          u.pixelDistanceCenter(f.at) < 32 * 18
        ) {
          // In a town hall's case it is the builder who cannot get out from among the Cannons: another goes
          if (j._1.isResourceDepot) stuck(u.id) = With.frame + 1920 else shunned(j._2) = With.frame + 960
          since -= u.id
        }
      })
    )
    // Who has been given a place keeps it until something stands there or he has tried long enough
    jobs = jobs.filter(j =>
      masons.exists(u =>
        u.id == j._1 && since.get(u.id).exists(s => s._1 == j._2._2 && With.framesSince(s._2) <= 240)
      ) && !With.units.ours.exists(b => b.unitClass.isBuilding && b.tileArea.contains(j._2._2))
    )
    // The town halls come first, for the Cannons cost more than the bases at home have
    val towns =
      f.town.filterNot(t => With.units.ours.exists(x => x.unitClass.isTownHall && x.tileTopLeft == t))
    masons.sortBy(u => towns.headOption.map(t => u.pixelDistanceCenter(t.center)).getOrElse(0.0)).filterNot(
      u => jobs.contains(u.id)
    ).foreach(u => {
      def can(what: UnitType, t: Tile): Boolean = !jobs.values.exists(_._2 == t) &&
        shunned.getOrElse(t, 0) < With.frame && With.game.canBuildHere(t.bwapi, what, u.bwapiUnit, true)
      // For the game a place where our own army stands is not free, and beside a large army none ever would be. They
      // step off it
      def roomy(what: UnitType, t: Tile): Boolean = !jobs.values.exists(_._2 == t) &&
        shunned.getOrElse(t, 0) < With.frame && With.game.hasPower(t.bwapi, what) &&
        area((what, t)).tiles.forall(x =>
          x.valid && With.game.isBuildable(x.bwapi, true) && !With.game.hasCreep(x.bwapi)
        )
      val pylon = cells.view.filter(_._2).map(_._1).find(can(
        UnitType.Protoss_Pylon,
        _
      )).map((UnitType.Protoss_Pylon, _))
      val cannon = cells.view.filterNot(_._2).map(_._1).find(roomy(
        UnitType.Protoss_Photon_Cannon,
        _
      )).map((UnitType.Protoss_Photon_Cannon, _))
      val dark = 3 * ours(UnitType.Protoss_Pylon) <= ours(UnitType.Protoss_Photon_Cannon) + 2 ||
        // The Pylons at home go with the base, and without their supply nobody who falls can be replaced
        towns.isEmpty && f.town.nonEmpty &&
        (With.self.minerals >= 600 && ours(UnitType.Protoss_Pylon) < 16 ||
          With.self.supplyTotal200 < 200 && With.self.supplyTotal200 < With.self.supplyUsed200 + 16)
      val town = towns.filter(_ => stuck.getOrElse(u.id, 0) < With.frame).find(can(
        UnitType.Protoss_Nexus,
        _
      )).map((UnitType.Protoss_Nexus, _))
      if (With.frame % 480 < 24 && towns.nonEmpty) With.logger.debug(
        f"CAMPAIGN fortress wants a Nexus at ${towns.mkString(" ")}, possible at ${town.map(_._2)}" +
          towns.map(t => {
            val r = new TileRectangle(t, 4, 3)
            f"; creep on ${r.tiles.count(x => With.game.hasCreep(x.bwapi))}, seen ${r.tiles.count(_.visible)}, there " +
              With.units.all.filter(x => x.alive && !x.flying && r.expand(1, 1).contains(x.tile)).map(x =>
                x.unitClass + " " + x.tile
              ).take(6).mkString(" ")
          }).mkString
      )
      // A block of its own for a Gateway, as far out as there is power: from home the new units come one by one, and
      // late
      val gate =
        if (
          ours(UnitType.Protoss_Photon_Cannon) >= 6 && towns.isEmpty && ours(UnitType.Protoss_Gateway) < 5 &&
          !jobs.values.exists(_._1 == UnitType.Protoss_Gateway)
        )
          blocks(middle, f).find(b => roomy(UnitType.Protoss_Gateway, b)).map((UnitType.Protoss_Gateway, _))
        else None
      if (town.isDefined) jobs += u.id -> town.get
      else if (gate.isDefined) jobs += u.id -> gate.get
      else if (With.blackboard.fortressSaves() || towns.nonEmpty && With.self.minerals < 550) {}
      else (if (dark && !jobs.values.exists(_._1 == UnitType.Protoss_Pylon)) pylon.orElse(cannon)
            else cannon.orElse(pylon)).foreach(j => jobs += u.id -> j)
    })
    // Those who stand where a builder is about to begin are moved off (Missions, "aside")
    MasonLog.sites = jobs.toVector.filter(j =>
      j._2._1 != UnitType.Protoss_Nexus &&
        masons.exists(u => u.id == j._1 && u.pixelDistanceCenter(area(j._2).center) < 32 * 8)
    ).map(j => area(j._2))
  }

  private def area(j: (UnitType, Tile)) = new TileRectangle(j._2, j._1.tileWidth, j._1.tileHeight)
  private def blocks(middle: Tile, f: Fortress): Seq[Tile] = (for (i <- -3 to 3; j <- -3 to 3)
    yield middle.add(5 * i, 5 * j))
    .filter(b =>
      b.valid && b.tileDistanceFast(middle) <= radius && {
        val t = new TileRectangle(b, 4, 4)
        !f.free.exists(r => t.tiles.exists(r.contains)) &&
        !f.town.exists(n => t.tiles.exists(new TileRectangle(n, 4, 3).expand(1, 1).contains)) &&
        !t.tiles.exists(x =>
          x.base.exists(y => y.townHallArea.contains(x) || y.resourcePathTiles.contains(x))
        )
      }
    )
    .sortBy(-_.tileDistanceFast(middle))

  private class StepAside(site: TileRectangle) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit =
      if (With.framesSince(MasonLog.ordered.getOrElse(u.id, -1000)) >= 24) {
        MasonLog.ordered(u.id) = With.frame
        val from = site.center
        u.bwapiUnit.move(from.project(
          if (u.pixel.pixelDistance(from) < 4) from.add(0, 32) else u.pixel,
          32 * 6
        ).walkableTile.center.bwapi)
      }
  }

  private class Lay(home: Pixel, job: Option[(UnitType, Tile)]) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = {
      val body = u.bwapiUnit
      val busy = body.getOrder == Order.PlaceBuilding || body.getOrder == Order.PlaceProtossBuilding
      // From far off the ground may be out of sight, so walk first
      if (u.pixelDistanceCenter(home) > 32 * 18) {
        if (With.framesSince(MasonLog.ordered.getOrElse(u.id, -1000)) >= 48) {
          MasonLog.ordered(u.id) = With.frame
          body.move(home.bwapi)
        }
      } else if (MasonLog.told + 120 < With.frame) {
        MasonLog.told = With.frame
        With.logger.debug(f"CAMPAIGN mason ${u.id} at ${u.tile} ${body.getOrder} busy $busy job $job")
      } else if (!busy) job.filter(j => With.self.minerals >= j._1.mineralPrice).foreach(j =>
        // Not every unit is looked at in every frame, so count from the last order
        if (With.framesSince(MasonLog.ordered.getOrElse(u.id, -1000)) >= 12) {
          MasonLog.ordered(u.id) = With.frame
          body.build(j._1, j._2.bwapi)
        }
      )
    }
  }
}
private[Campaign] object MasonLog {
  var sites: Vector[TileRectangle] = Vector.empty
  var told                         = -1000
  val ordered                      = new scala.collection.mutable.HashMap[Int, Int]
}
