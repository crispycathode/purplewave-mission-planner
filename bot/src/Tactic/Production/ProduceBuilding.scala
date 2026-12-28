package Tactic.Production

import Information.Counting.MacroCounter
import Lifecycle.With
import Macro.Requests.RequestBuildable
import Mathematics.Maff
import Mathematics.Points.{Tile, TileRectangle}
import Micro.Agency.BuildIntent
import Performance.Cache
import Placement.Access.{Foundation, PlacementQuery}
import Placement.Architecture.ArchitecturalAssessment
import Placement.Templating.PointAnything
import Planning.ResourceLocks.{LockCurrencyFor, LockTiles, LockUnits}
import ProxyBwapi.Races.{Neutral, Protoss, Terran, Zerg}
import ProxyBwapi.UnitClasses.UnitClass
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Utilities.?
import Utilities.Time.Forever
import Utilities.UnitCounters.CountOne
import Utilities.UnitPreferences.{PreferAll, PreferClose, PreferIf}

class ProduceBuilding(requestArg: RequestBuildable, expectedFramesArg: Int) extends Production {
  setRequest(requestArg, expectedFramesArg)
  val buildingClass   : UnitClass           = request.unit.get
  val builderMatcher  : UnitClass           = buildingClass.whatBuilds._1
  val placementQuery  : PlacementQuery      = requestArg.placement.getOrElse(new PlacementQuery(buildingClass))
  val tileLock        : LockTiles           = new LockTiles(this)
  val currencyLock    : LockCurrencyFor     = new LockCurrencyFor(this, buildingClass)
  val builderLock     : LockUnits           = new LockUnits(this, builderMatcher, CountOne, interruptable = false)
  var orderedTile     : Option[Tile]        = None
  var foundation      : Option[Foundation]  = None
  var intendAfter     : Option[Int]         = None

  private var _trainee: Option[FriendlyUnitInfo] = None
  private val recycledBuilder = new Cache(() => ?(
    builderMatcher == Protoss.Probe && ! foundation.flatMap(_.tile.metro).exists(_.bases.exists(b => b.isOurs && b.workerCount >= 6)),
    Maff.minBy(With.units.ours.filter(u =>
      Protoss.Probe(u)
        && (  u.intent.toScoutTiles .exists(t =>  foundation.exists(_.tile.groundTiles(t)       < 40))
          ||  u.intent.toBuild      .exists(b =>  foundation.exists(_.tile.groundTiles(b.tile)  < 40)))))(u => foundation.map(f => u.pixelDistanceTravelling(f.tile)).getOrElse(0.0)),
    None))
  private val proposedBuilder = new Cache(() => recycledBuilder().orElse(builderLock.inquire().flatMap(_.headOption)))

  def builder             : Option[FriendlyUnitInfo]  = recycledBuilder().orElse(builderLock.units.headOption)
  def desiredTile         : Option[Tile]              = trainee.map(_.tileTopLeft).orElse(foundation.map(_.tile))
  override def trainee    : Option[FriendlyUnitInfo]  = _trainee
  override def hasSpent   : Boolean                   = trainee.exists(b => MacroCounter.countExtant(b)(buildingClass) > 0)
  override def isComplete : Boolean                   = trainee.exists(b => MacroCounter.countComplete(b)(buildingClass) > 0)
  override def expectTrainee(candidate: FriendlyUnitInfo): Boolean = {
    var output = orderedTile.contains(candidate.tileTopLeft) && buildingClass(candidate)
    output ||= candidate.buildUnit.exists(builder.contains)
    if (output) { _trainee = Some(candidate) }
    output
  }

  /** Missions start with buildings of their own, which can leave no room for the planned layouts.
    * Then any legal spot near home will do, with a free tile all round so that nobody is walled in. */
  private var improvised: Option[Tile] = None
  /** Who was last on the way to found a base. */
  private var sent: Option[FriendlyUnitInfo] = None
  private def explain(): Unit = { if (buildingClass.requiresPsi && request.placement.isEmpty && ! Campaign.WayOut.spent) Campaign.Economy.noRoom(); if (Campaign.Campaign.active && With.framesSince(ProduceBuilding.explained) > 480) {
    ProduceBuilding.explained = With.frame
    val why = placementQuery.foundations.groupBy(f => if ( ! With.groundskeeper.isFree(f.tile, buildingClass.tileWidthPlusAddon, buildingClass.tileHeight)) "reserved" else With.architecture.assess(f.tile, buildingClass, expectedFrames).toString).map(p => p._1 + " " + p._2.size)
    With.logger.debug(f"CAMPAIGN no place for $buildingClass, planned spots: ${why.mkString(", ")}")
  } }
  private var soughtAt: Int = - 10000
  /** Where a town has moved the layout prefers the side of the enemy, thirty tiles out, and no builder gets there alive. */
  private def nearFirst(all: Seq[Foundation]): Seq[Foundation] =
    if ( ! Campaign.Campaign.active || ! With.self.isTerran || ! Campaign.Campaign.moved || buildingClass.isTownHall || buildingClass.isGas || request.placement.nonEmpty) all else {
      val halls = With.geography.ourBases.filter(_.townHall.exists( ! _.flying)).map(_.townHallTile)
      if (halls.isEmpty) all else all.sortBy(f => halls.map(_.tileDistanceFast(f.tile)).min.toInt / 6)
    }
  /** The game may refuse a place for as long as somebody stands on it, a sieged Tank for one, and supply must not wait
    * for that. With the money there and twenty seconds gone, take another place. */
  private var trying: Option[(Tile, Int)] = None
  private def giveUp(): Unit = if (Campaign.Campaign.active && ! With.self.isProtoss && ( ! buildingClass.isTownHall || macroHatch) && ! buildingClass.isGas) {
    if (desiredTile.isEmpty || ! builder.exists(_.alive) || ! currencyLock.satisfied || ! trying.exists(t => desiredTile.contains(t._1))) trying = desiredTile.map((_, With.frame))
    else if (With.framesSince(trying.get._2) > 24 * 20) {
      With.logger.debug(f"CAMPAIGN gives up $buildingClass at ${trying.get._1}, builder at ${builder.get.tile} ${builder.get.order}: " + With.units.ours.filter(u => ! u.unitClass.isWorker && foundation.exists(f => new TileRectangle(f.tile, buildingClass.tileWidthPlusAddon, buildingClass.tileHeight).expand(1, 1).contains(u.tile))).map(_.unitClass.toString).take(5).mkString(", "))
      ProduceBuilding.refused(trying.get._1) = With.frame
      trying = None; foundation = None; improvised = None
    }
  }
  /** A Hatchery for more larvae, asked for with a place in mind. Without one it is a new base. */
  private def macroHatch: Boolean = buildingClass == Zerg.Hatchery && request.placement.nonEmpty
  /** Near by air may be a long way round on foot, and in Brood War Terran mission 6 the way round is closed. */
  private def nearOnFoot(hall: Tile, t: Tile): Boolean = t.walkableTile.groundPixels(hall.walkableTile) < 32 * 24
  private def improvise: Option[Tile] = {
    if (With.framesSince(soughtAt) < 72) return None // The search is slow, so not every frame
    soughtAt = With.frame
    if ( ! Campaign.Campaign.active || buildingClass.isGas || buildingClass.isTownHall && ! macroHatch) return None
    val w = buildingClass.tileWidthPlusAddon
    val h = buildingClass.tileHeight
    // What was asked for at one base is of no use at another, and would be asked for again and again
    val bases = placementQuery.requirements.base
    val halls = if (bases.nonEmpty) bases.map(_.townHallTile) else { val ours = With.geography.ourBases.filter(_.townHall.isDefined).filterNot(Campaign.Economy.barren.contains).map(_.townHallTile); if (ours.isEmpty) Seq(With.geography.home) else ours }
    def clear(t: Tile): Boolean = t.valid && With.grids.walkable.get(t) && ! t.units.exists(u => u.unitClass.isBuilding && ! u.flying)
    def onMiningPath(t: Tile): Boolean = t.base.exists(b => b.townHallArea.contains(t) || b.resourcePathTiles.contains(t))
    val addons = With.units.ours.filter(u => ! u.flying && u.isAny(Terran.Factory, Terran.Starport, Terran.ScienceFacility)).map(u => new TileRectangle(u.tileTopLeft.add(4, 1), 2, 2)).toVector
    val legal = halls.view.flatMap(hall => for (r <- 3 to 24; x <- -r to r; y <- -r to r if Math.max(Math.abs(x), Math.abs(y)) == r) yield hall.add(x, y))
      .filter(t => bases.isEmpty || bases.exists(t.base.contains))
      .filter(t => t.valid && t.add(w, h).valid)
      .filter(t => ! buildingClass.requiresPsi || (if (h == 3) With.grids.psi3Height.isSet(t) else With.grids.psi2Height.isSet(t)))
      .filter(t => With.architecture.assess(t, buildingClass, expectedFrames) == ArchitecturalAssessment.Accepted && With.groundskeeper.isFree(t, w, h))
      .filter(t => ! new TileRectangle(t, w, h).tiles.exists(onMiningPath))
      .filter(t => ! With.self.isTerran || ! Campaign.Campaign.moved || halls.exists(nearOnFoot(_, t)))
      // Not where a building of ours has room for its add-on
      .filterNot(t => { val here = new TileRectangle(t, w, h); addons.exists(_.intersects(here)) })
      .filterNot(t => ProduceBuilding.refused.get(t).exists(With.framesSince(_) < 24 * 60)) // Else the first of the list would be found and turned down again and again
      .take(if (With.self.isZerg) 150 else 60)
      .toVector
    if (With.framesSince(ProduceBuilding.explained) > 480) With.logger.debug(f"CAMPAIGN looks for a place for $buildingClass round ${halls.mkString(" ")}, ${bases.size} bases asked for: ${legal.size} legal ${legal.take(8).mkString(" ")}, refused ${legal.count(ProduceBuilding.refused.contains)}")
    legal.find(t => (for (x <- -1 to w; y <- -1 to h) yield t.add(x, y)).forall(clear) && ! Campaign.WayOut.shutsIn(t, buildingClass)).orElse(legal.find( ! Campaign.WayOut.shutsIn(_, buildingClass, most = if (With.self.isZerg) 12 else 6)))
  }

  override def onUpdate(): Unit = {
    // Populate the trainee manually.
    // This step may rarely be necessary because the expectTrainee() process can theoretically fail when:
    // 1. We command a builder to build at X
    // 2. We command a builder to build at Y
    // 3. While the second command hasn't been executed due to latency, the builder constructs a building at X
    lazy val underConstructionByBuilder = builder
      .flatMap(_.buildUnit)
      .flatMap(_.friendly)
      .filter(buildingClass)
      .filter(_.producer.contains(this))
    lazy val candidates = builder.map(knownBuilder => With.units.ours
      .filter(buildingClass)
      .filterNot(_.complete)
      .filter(_.producer.forall(==))
      .filter(_.pixelDistanceEdge(knownBuilder) < 32 * 4)
      .filter(u => placementQuery.acceptExisting(u.tileTopLeft))
      .filter(MacroCounter.countComplete(_)(buildingClass) == 0)).getOrElse(Seq.empty)
    _trainee = _trainee
      .filter(_.alive)
      .filterNot(Neutral.Geyser)
      .filter(t => MacroCounter.countExtant(t)(buildingClass) > 0)
      .orElse(underConstructionByBuilder)
      .orElse(candidates.find(candidate => orderedTile.contains(candidate.tileTopLeft)))
      .orElse(candidates.find(candidate => desiredTile.contains(candidate.tileTopLeft)))
      .orElse(Maff.minBy(candidates)(_.frameDiscovered))
    trainee.foreach(_.friendly.foreach(_.setProducer(this)))
    orderedTile = trainee.map(_.tileTopLeft).orElse(orderedTile)

    if (buildingClass.isTownHall && ! macroHatch && trainee.isEmpty) {
      sent.filterNot(_.alive).foreach(_ => foundation.flatMap(_.tile.base).foreach(Campaign.Economy.workerLost))
      sent = builder.filter(_.alive)
      if (Campaign.Campaign.active) foundation = foundation.filter(f => placementQuery.townHallFoundations.exists(_.tile == f.tile))
    }

    if (trainee.isEmpty) {
      if (expectedFrames > With.blackboard.maxBuilderTravelFrames()) return
      if (Campaign.Campaign.townAloft && ! buildingClass.isTownHall) { foundation = None; return }
      if (request.placement.isEmpty) {
        placementQuery.resetDefaults(buildingClass) // Reset placement preferences, in case eg. we no longer control some base
      }
      // While room for Gateways is short, the next Pylon goes where it makes the most of it
      lazy val light = if (buildingClass == Protoss.Pylon && request.placement.isEmpty) Campaign.Economy.powerSpot.map(Foundation(_, new PointAnything)) else None
      lazy val candidateFoundations = light.toSeq ++ nearFirst(placementQuery.foundations)
        // A Hatchery for larvae stands with the others, not wherever the layout has room
        .filter(f => buildingClass.isTownHall || buildingClass.isGas || Campaign.Economy.outOfTheWay(f.tile, buildingClass, placementQuery.requirements.base))
        // After the town has moved, the layout still has sites at the old place and in the open: no building of ours goes far from a hall
        .filter(f => ! With.self.isTerran || ! Campaign.Campaign.active || buildingClass.isTownHall || buildingClass.isGas || request.placement.nonEmpty || {
          val halls = With.geography.ourBases.filter(_.townHall.exists( ! _.flying))
          val far = if (Campaign.Campaign.moved) 16 else 28 // Where the town has landed the layout only has sites on the way out
          halls.isEmpty || halls.exists(b => b.townHallTile.tileDistanceFast(f.tile) < far && Campaign.Campaign.sameGround(b.townHallTile, f.tile) && ( ! Campaign.Campaign.moved || nearOnFoot(b.townHallTile, f.tile))) })
        .filter(f => ! Campaign.Campaign.active || ! macroHatch || With.geography.ourBases.exists(b => b.townHall.isDefined && b.heart.tileDistanceFast(f.tile) < 14))
      var candidateIndex = 0
      do {
        if (foundation.isEmpty || builder.isEmpty) {
          if (candidateIndex >= candidateFoundations.length) {
            improvised = improvise
            foundation = improvised.map(Foundation(_, new PointAnything))
            Campaign.Economy.improvised ++= improvised
            if (foundation.isEmpty) { explain(); return }
          } else {
            foundation = Some(candidateFoundations(candidateIndex))
            if (candidateIndex == 0 && light.isDefined) improvised = light.map(_.tile)
            candidateIndex += 1
          }
        }
        foundation = foundation.filter(f => With.architecture.assess(f.tile, buildingClass, expectedFrames) == ArchitecturalAssessment.Accepted)
        foundation = foundation.filter(f => With.groundskeeper.isFree(f.tile, buildingClass.tileWidthPlusAddon, buildingClass.tileHeight))
        foundation = foundation.filter(f => improvised.contains(f.tile) || placementQuery.accept(f))
        foundation = foundation.filterNot(f => ProduceBuilding.refused.get(f.tile).exists(With.framesSince(_) < 24 * 60))
        foundation = foundation.filter(f => ! Campaign.WayOut.shutsIn(f.tile, buildingClass))
      } while (foundation.isEmpty)
      if (foundation.isEmpty) return
      With.architecture.assumePlacement(foundation.get.tile, buildingClass, expectedFrames) // Mainly needed so we know what will be powered in the future
      if ( ! tileLock.acquireTiles(new TileRectangle(foundation.get.tile, buildingClass.tileWidthPlusAddon, buildingClass.tileHeight).tiles)) {
        With.logger.warn(f"Failed to acquire tiles for $this at ${foundation.get.tile}")
        return
      }
    }

    if (desiredTile.isEmpty) return
    if (request.minStartFrame > 0 && request.minStartFrame > With.frame + Math.max(builderTravelFrames, incomeFrames)) return
    if ( ! hasSpent) { currencyLock.acquire() }
    if ( ! needBuilder) {
      builderLock.release()
      return
    }

    // Find an appropriate builder (or make sure we use the current builder) (or use a recycled builder)
    if (recycledBuilder().isEmpty) {
      val desiredZone = desiredTile.map(_.zone)
      if (trainee.exists(_.buildUnit.isDefined)) {
        builderLock.matcher = trainee.get.buildUnit.contains
      } else if ( ! builderLock.satisfied && desiredZone.exists(_.bases.exists(_.workerCount > 5))) {
        // Performance optimization: Only consider workers in the same zone when we have a lot available
        builderLock.matcher = unit => desiredZone.contains(unit.zone) && builderMatcher(unit)
      } else {
        builderLock.matcher = unit => builderMatcher(unit)
      }

      // When building placement changes we want a builder closer to the new placement
      if (orderedTile.isDefined && orderedTile != desiredTile) {
        builderLock.release()
      }
      builderLock.setPreference(PreferAll(PreferIf(builder.contains), PreferClose(desiredTile.get.center))).acquire()
    }

    if (intendAfter.isDefined) {
      if (With.frame < intendAfter.get) return
      orderedTile = None
      intendAfter = None
    }
    
    if (trainee.isEmpty) { giveUp(); if (desiredTile.isEmpty) return }
    if (recycledBuilder().isDefined || builderLock.satisfied) {
      val intent = recycledBuilder().map(_.intent).filter(_.frameCreated >= With.frame).getOrElse(builder.get.intend(this))
      if (trainee.isEmpty) {
        if (orderedTile.exists( ! desiredTile.contains(_))) {
          // The building placement has changed. This puts us at risk of building the same building twice.
          // We've already sent the builder out. We need to recall them if they haven't already started.
          // If we just issue another build order, latency may mean that they just started the building in the old location
          // Then, we wait to see if they have in fact started.
          //
          // Steps:
          // 1. Recall the builder
          // 2. Wait for the order to take effect
          intendAfter = Some(With.frame + 24)
          intent
            .setCanFight(false)
            .addBuild(BuildIntent(buildingClass, desiredTile.get, startNow = false))
            .setTerminus(desiredTile.map(_.center))
        } else {
          orderedTile = desiredTile
          intent
            .setCanFight(false)
            .addBuild(BuildIntent(buildingClass, desiredTile.get, startNow = hasSpent || currencyLock.satisfied))
            .setTerminus(orderedTile.map(_.center))
          builder.filter(Zerg.Drone).foreach(drone => _trainee = Some(drone))
        }
      } else if (buildingClass.isTerran) {
        intent
          .setCanFight(false)
          .setFinish(trainee)
      }
    }
  }

  def builderTravelFramesMax            : Double = With.blackboard.maxBuilderTravelFrames() * (1 + Maff.fromBoolean(desiredTile.get.base.exists( ! _.owner.isUs)))
  def builderTravelFrames               : Double = proposedBuilder().map(_.framesToTravelTo(desiredTile.get.center)).getOrElse(Forever()).toDouble
  def builderTravelHysteresisFrames     : Double = ?(builder.isDefined, 48, 24)     + ?(builder.exists(b => desiredTile.exists(t => ! b.zone.bases.exists(_.townHall.exists(h => h.isOurs && h.complete)))), 480, 0)
  def builderTravelHysteresisMultiplier : Double = ?(builder.isDefined, 1.35, 1.2)
  def builderAdvanceFrames              : Double = builderTravelHysteresisFrames + builderTravelHysteresisMultiplier * builderTravelFrames
  def incomeFrames                      : Double = Math.max(
    Maff.nanToN(if (buildingClass.mineralPrice  == 0) 0 else buildingClass.mineralPrice / With.accounting.ourIncomePerFrameMinerals, Forever()),
    Maff.nanToN(if (buildingClass.gasPrice      == 0) 0 else buildingClass.gasPrice     / With.accounting.ourIncomePerFrameGas, Forever()))

  def needBuilder: Boolean = {
    if (trainee.isDefined)                                    return buildingClass.isTerran
    if (desiredTile.isEmpty)                                  return false
    if (currencyLock.expectedFrames > builderTravelFramesMax) return false
    if (proposedBuilder().isEmpty)                            return false
    builderAdvanceFrames >= currencyLock.expectedFrames
  }
}

object ProduceBuilding {
  var explained: Int = - 10000
  val refused = new scala.collection.mutable.HashMap[Tile, Int]
}
