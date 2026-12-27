package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import Micro.Actions.Action
import ProxyBwapi.Techs.Techs
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Tactics.Tactic
import bwapi.{Order => Doing, TechType, TilePosition, UnitType}
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** One standing order, from the list "orders" in plans/<mission>.json. Each covers every unit of the kinds it names,
  * now or later, and keeps them out of every squad. A unit belongs to the first order that names it. Places are tiles
  * unless said otherwise.
  *
  *   who       BWAPI unit type names. The only field that is required.
  *   route     [[x,y],...] places to pass, in order. Without a target, the units stay at the last one.
  *   target    BWAPI unit type of one enemy. At the end of the route they wait for each other (25 seconds at most),
  *             then strike it and nothing else, whatever shoots at them.
  *   approach  [[x,y],...] places to pass on the way from there to the target, the last one close enough to see it.
  *             Or a list of several such ways: the units take turns, so that they do not queue at one gap.
  *   guards    a share from 0 to 1 who, having come near, fight whatever is there instead of striking: with 0.25,
  *             every fourth unit.
  *   needs     how many nuclear missiles must be ready before a wave sets out.
  *   hold      seconds to stand at the end of the approach, until the target has lost a fifth of its health.
  *   nuke      true, for Ghosts: once their muster is reached and a missile is ready, follow the strikers of the other
  *             orders in, and call it down beside the target.
  *   reach     in pixels: on the approach, and until within reach of the target, they fight whatever comes this near,
  *             detectors on the ground too.
  *   spots     [[x,y],...] in pixels: where each stands to strike, the toughest unit first. Without it, wherever there
  *             is room.
  *   muster    [[x,y]] one place to collect before setting out. Without it they set out at once.
  *   wave      how many must be at the muster before all of those there set out. Later units form the next wave.
  *   work      true: these are workers who stay at the town hall nearest to them, mine there, fill a gas building, and
  *             repair damaged Bunkers and town halls if they can. They fight off ground units that come within 9 tiles
  *             of the town hall, if they are many enough. Ignores the other fields but "build".
  *   build     [[type, x, y, after],...] what these workers build, in order, as near to that tile as the game allows.
  *             "after" may be left out: a type we must have first. A supply building is not taken in turn but built
  *             whenever that race is within 9 of its supply limit.
  *   garrison  true: get into the nearest Bunker with room, else hold position. Ignores the other fields.
  */
case class StandingOrder(
    kinds: Set[String],
    route: Vector[Tile],
    target: Option[UnitType],
    spots: Vector[Pixel],
    garrison: Boolean,
    wave: Int = 1,
    muster: Option[Tile] = None,
    work: Boolean = false,
    build: Vector[(UnitType, Tile, Option[UnitType])] = Vector.empty,
    approach: Vector[Vector[Tile]] = Vector.empty,
    guards: Double = 0.0,
    reach: Int = 0,
    needs: Int = 0,
    hold: Int = 0,
    nuke: Boolean = false
) {
  def takes(unit: FriendlyUnitInfo): Boolean = kinds.contains(unit.unitClass.bwapiType.toString)
}

object StandingOrder {

  /** The building that some workers would start now if there were money. Production may hold back for it. */
  var wanted: Option[UnitType] = None

  def read(plan: Option[Json]): Vector[StandingOrder] = plan
    .filter(_.has("orders"))
    .map(_.at("orders").asJsonList.asScala.map(one).toVector)
    .getOrElse(Vector.empty)

  private def one(json: Json): StandingOrder = {
    def number(key: String, otherwise: Int): Int =
      Option(json.at(key)).map(_.asInteger.intValue).getOrElse(otherwise)

    StandingOrder(
      kinds = json.at("who").asJsonList.asScala.map(_.asString).toSet,
      route = Goal.tiles(json.at("route")),
      target = Option(json.at("target")).map(name => UnitType.valueOf(name.asString)),
      spots = Option(json.at("spots"))
        .map(_.asJsonList.asScala.map(at => Pixel(at.at(0).asInteger, at.at(1).asInteger)).toVector)
        .getOrElse(Vector.empty),
      garrison = json.has("garrison"),
      wave = number("wave", 1),
      muster = Goal.tiles(json.at("muster")).headOption,
      work = json.has("work"),
      build = Option(json.at("build")).map(buildings).getOrElse(Vector.empty),
      approach = Option(json.at("approach"))
        .filter(_.asJsonList.size > 0)
        .map(ways =>
          if (ways.at(0).at(0).isArray) ways.asJsonList.asScala.map(Goal.tiles).toVector
          else Vector(Goal.tiles(ways))
        )
        .getOrElse(Vector.empty),
      guards = Option(json.at("guards")).map(_.asDouble.doubleValue).getOrElse(0.0),
      reach = number("reach", 0),
      needs = number("needs", 0),
      hold = number("hold", 0),
      nuke = json.has("nuke")
    )
  }

  /** The list "build", without what the limits forbid. */
  private def buildings(json: Json): Vector[(UnitType, Tile, Option[UnitType])] =
    json.asJsonList.asScala
      .map(item =>
        (
          UnitType.valueOf(item.at(0).asString),
          Tile(item.at(1).asInteger, item.at(2).asInteger),
          Option(item.asJsonList).filter(_.size > 3).map(list => UnitType.valueOf(list.get(3).asString))
        )
      )
      .filter { case (building, _, _) => Campaign.limits.build.allows(building) }
      .toVector
}

/** Carries out the blackboard's standing orders. The units are kept out of squads by MissionPlanner.keepOut. */
class TacticOrders extends Tactic {

  /** How far along the route each unit has come. */
  private val routeStep = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** Who has set out from the muster. */
  private val setOut = new mutable.HashSet[FriendlyUnitInfo]

  /** Who is off to strike, from the end of the route. */
  private val strikers = new mutable.HashSet[FriendlyUnitInfo]

  /** The place in "spots" that each has taken. */
  private val spotOf = new mutable.HashMap[FriendlyUnitInfo, Pixel]
  private val health = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** How far along the approach each striker has come. */
  private val approachStep = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** Whether each striker is one of the "guards", and how many have been asked. */
  private val isGuard = new mutable.HashMap[FriendlyUnitInfo, Boolean]
  private var asked   = 0

  /** Which of several approaches each striker takes, and the last one given out. */
  private val laneOf   = new mutable.HashMap[FriendlyUnitInfo, Int]
  private var lastLane = -1

  /** When somebody first stood at the end of the approach, and at the end of the route. */
  private val approached = new mutable.HashMap[StandingOrder, Int]
  private val firstThere = new mutable.HashMap[StandingOrder, Int]
  private val told       = new mutable.HashMap[StandingOrder, Int]

  /** The units of an order, the toughest first. */
  private def takers(order: StandingOrder): Vector[FriendlyUnitInfo] = With.units.ours
    .filter(unit =>
      unit.complete && !unit.loaded && With.blackboard.orders().find(_.takes(unit)).contains(order)
    )
    .toVector
    .sortBy(unit => (-unit.unitClass.maxTotalHealth, unit.id))

  override def units: Seq[FriendlyUnitInfo] = With.blackboard.orders().flatMap(takers)

  override def launch(): Unit = With.blackboard.orders().foreach(order => {
    val all    = takers(order)
    val target = order.target.flatMap(kind =>
      With.units.enemy.find(enemy => enemy.unitClass.bwapiType == kind && enemy.alive)
    )
    if (order.work) work(order, all)
    else if (order.nuke) nuke(order, all, target)
    else if (order.garrison) all.foreach(_.intend(this).setAction(Garrison))
    else if (all.nonEmpty) {
      leaveMuster(order, all)
      followRoute(order, all)
      beginStrike(order, all)
      takeSpots(order)
      logProgress(order, all, target)
      all.filter(strikers.contains).foreach(logHurt)
      all.foreach(unit => unit.intend(this).setAction(nextAction(order, unit, target)))
    }
  })

  ///////////////////////////
  // Marching and striking //
  ///////////////////////////

  private def leaveMuster(order: StandingOrder, all: Vector[FriendlyUnitInfo]): Unit = {
    val home = all.filterNot(setOut.contains)
    if (
      order.muster.isEmpty
      || missiles >= order.needs
      && home.count(_.pixelDistanceCenter(order.muster.get.center) < 32 * 8) >= order.wave
    ) {
      setOut ++= home
      if (home.nonEmpty) {
        val kinds = home.map(_.unitClass.toString).distinct.mkString(", ")
        With.logger.debug(f"CAMPAIGN order: ${home.size} set out, $kinds")
      }
    }
  }

  private def followRoute(order: StandingOrder, all: Vector[FriendlyUnitInfo]): Unit =
    all.filter(setOut.contains).foreach(unit => {
      // A crowd cannot stand on one tile
      def nearEnough(step: Int): Int = if (step == order.route.size - 1 && order.wave > 1) 32 * 4 else 96

      var step = routeStep.getOrElse(unit, 0)
      while (
        step < order.route.size
        && unit.pixelDistanceCenter(order.route(step).center) < nearEnough(step)
      ) step += 1
      routeStep(unit) = step
    })

  private def beginStrike(order: StandingOrder, all: Vector[FriendlyUnitInfo]): Unit = {
    val waiting = all.filter(unit => setOut.contains(unit) && !strikers.contains(unit))
    val there   = waiting.filter(routeStep(_) >= order.route.size)
    if (there.nonEmpty) firstThere.getOrElseUpdate(order, With.frame)
    // Whoever is more than 25 seconds late follows alone
    if (
      order.target.isDefined
      && there.nonEmpty
      && (there.size == waiting.size || With.framesSince(firstThere(order)) > 24 * 25)
    ) {
      strikers ++= there
      firstThere -= order
      With.logger.debug(f"CAMPAIGN order: ${there.map(_.unitClass).mkString(", ")} strike")
    }
  }

  private def takeSpots(order: StandingOrder): Unit = strikers
    .filter(unit => order.takes(unit) && unit.alive && !spotOf.contains(unit))
    .toVector
    .sortBy(unit => (-unit.unitClass.maxTotalHealth, unit.id))
    .foreach(unit =>
      order.spots
        .find(spot => !spotOf.exists { case (owner, taken) => owner.alive && taken == spot })
        .foreach(spotOf(unit) = _)
    )

  private def nextAction(
      order: StandingOrder,
      unit: FriendlyUnitInfo,
      target: Option[UnitInfo]
  ): Action =
    if (!setOut.contains(unit)) new Walk(order.muster.get.center, near = 32 * 5)
    else if (strikers.contains(unit)) strike(order, unit, target)
    else new Walk(
      order.route.lift(Math.min(routeStep(unit), order.route.size - 1)).map(_.center).getOrElse(unit.pixel),
      near = if (routeStep(unit) >= order.route.size && order.wave > 1) 32 * 4 else 48
    )

  private def strike(order: StandingOrder, unit: FriendlyUnitInfo, target: Option[UnitInfo]): Action = {
    val way =
      if (order.approach.isEmpty) Vector.empty
      else order.approach(laneOf.getOrElseUpdate(unit, { lastLane += 1; lastLane }) % order.approach.size)
    var step = approachStep.getOrElse(unit, 0)
    while (step < way.size && unit.pixelDistanceCenter(way(step).center) < 96) step += 1
    approachStep(unit) = step

    val atTarget = target.exists(enemy => enemy.visible && unit.pixelDistanceEdge(enemy) < 24)
    val foe      =
      if (order.reach == 0 || atTarget) None
      else Maff.minBy(With.units.enemy.filter(enemy =>
        enemy.visible
          && !enemy.flying
          && !enemy.invincible
          && (enemy.canAttackGround
            || enemy.unitClass.isBuilding
            && enemy.unitClass.isDetector
            && !order.target.contains(enemy.unitClass.bwapiType))
          && !enemy.unitClass.isWorker
          && unit.pixelDistanceEdge(enemy) < order.reach
      ))(unit.pixelDistanceEdge(_))

    if (foe.isDefined) new Fight(foe.get)
    else if (
      step >= way.size
      && order.hold > 0
      && way.nonEmpty
      && !target.exists(enemy => enemy.hitPoints < enemy.unitClass.maxHitPoints * 0.8)
      && With.framesSince(approached.getOrElseUpdate(order, With.frame)) < 24 * order.hold
    ) new Walk(way.last.center, near = 32 * 3)
    else if (step < way.size) new Walk(way(step).center)
    else if (isGuard.getOrElseUpdate(unit, nextIsGuard(order.guards)))
      new Guard(target.map(_.pixel).getOrElse(unit.pixel))
    else new Strike(target, spotOf.get(unit))
  }

  /** Counts one more striker, and says whether the share of guards calls for one now. */
  private def nextIsGuard(share: Double): Boolean = {
    asked += 1
    Math.floor(asked * share) > Math.floor((asked - 1) * share)
  }

  private def logProgress(
      order: StandingOrder,
      all: Vector[FriendlyUnitInfo],
      target: Option[UnitInfo]
  ): Unit =
    if (
      order.target.isDefined
      && all.exists(setOut.contains)
      && With.framesSince(told.getOrElse(order, -1000)) > 60
    ) {
      told(order) = With.frame
      val who = all.map(unit =>
        f"${unit.unitClass} ${unit.pixel} ${unit.hitPoints}+${unit.shieldPoints} ${unit.order}"
      )
      val aim = target.map(enemy =>
        f" | target ${enemy.hitPoints} ${if (enemy.visible) "seen" else "unseen"}"
      )
      val near = With.units.enemy
        .filter(enemy => enemy.visible && enemy.pixelDistanceCenter(all.head) < 32 * 9)
        .groupBy(_.unitClass.toString)
        .map { case (name, enemies) => name + " " + enemies.size }
      With.logger.debug(
        "CAMPAIGN order: " + who.mkString("; ") + aim.getOrElse("") + " | near " + near.mkString(", ")
      )
    }

  /** When a striker has lost health: who did it, and what may have given it away. */
  private def logHurt(unit: FriendlyUnitInfo): Unit = {
    val now = unit.hitPoints + unit.shieldPoints
    if (health.get(unit).exists(_ - now >= 10)) {
      val attackers = With.units.enemy
        .filter(enemy =>
          enemy.visible && (
            enemy.bwapiUnit.getOrderTarget == unit.bwapiUnit
              || enemy.bwapiUnit.getTarget == unit.bwapiUnit
          )
        )
        .map(enemy => f"${enemy.unitClass} ${enemy.pixel}")
        .take(8)
      val detectors = With.units.enemy
        .filter(enemy =>
          enemy.unitClass.isDetector && enemy.visible && enemy.pixelDistanceCenter(unit) < 32 * 13
        )
        .map(enemy => f"${enemy.unitClass} ${enemy.pixelDistanceCenter(unit)}%.0f")
      val bullets = With.game.getBullets.toArray(Array.empty[bwapi.Bullet]).map(_.getType).distinct
      With.logger.debug(
        f"CAMPAIGN striker ${unit.id} ${unit.unitClass} hurt at ${unit.pixel}: ${health(unit)} to $now by " +
          attackers.mkString(", ") +
          " | detectors " + detectors.mkString(", ") +
          " bullets " + bullets.mkString(", ")
      )
    }
    health(unit) = now
  }

  /////////////
  // Workers //
  /////////////

  /** Who is building now, since when, and how many of the kind there were. */
  private case class Builder(worker: FriendlyUnitInfo, since: Int, count: Int)

  /** The mineral patch or gas building where each worker mines. */
  private val patch = new mutable.HashMap[FriendlyUnitInfo, UnitInfo]

  /** How many of its list each order has built. */
  private val built = new mutable.HashMap[StandingOrder, Int]

  /** When each unit last got a command. */
  private val commandedAt = new mutable.HashMap[FriendlyUnitInfo, Int]

  private var builder: Option[Builder]               = None
  private var site: Option[(UnitType, TilePosition)] = None

  private def work(order: StandingOrder, all: Vector[FriendlyUnitInfo]): Unit = {
    build(order, all)
    val halls   = With.units.ours.filter(unit => unit.unitClass.isTownHall && unit.complete).toVector
    val patches = With.units.neutral
      .filter(field =>
        field.unitClass.isMinerals
          && field.mineralsLeft > 0
          && halls.exists(_.pixelDistanceCenter(field) < 32 * 13)
      )
      .toVector
    val gas = With.units.ours
      .filter(unit => unit.unitClass.isGas && unit.complete && unit.gasLeft > 0)
      .toVector
    patch.keys.filterNot(all.contains).toVector.foreach(patch.remove)
    val mending  = menders(all)
    val fighting = fighters(all, halls)

    all
      .filterNot(unit => builder.exists(_.worker == unit) || unit.bwapiUnit.isConstructing)
      .foreach(unit => {
        val body = unit.bwapiUnit
        if (fighting.contains(unit)) {
          val foe = fighting(unit).bwapiUnit
          unit.intend(this).setAction(new Once(if (body.getOrderTarget != foe) body.attack(foe)))
        } else if (mending.contains(unit)) {
          val building = mending(unit).bwapiUnit
          unit.intend(this).setAction(new Once(if (!body.isRepairing) body.repair(building)))
        } else mine(unit, halls, patches, gas)
      })
  }

  /** The first three workers near each damaged Bunker or town hall, with the building they repair. */
  private def menders(all: Vector[FriendlyUnitInfo]): Map[FriendlyUnitInfo, FriendlyUnitInfo] = {
    val hurt = With.units.ours
      .filter(unit =>
        unit.complete
          && unit.unitClass.isBuilding
          && unit.unitClass.isTerran
          && unit.hitPoints < unit.unitClass.maxHitPoints * 0.8
          && (unit.unitClass.isTownHall || unit.unitClass.bwapiType == UnitType.Terran_Bunker)
      )
      .toVector
    hurt.flatMap(building =>
      all
        .filter(_.pixelDistanceCenter(building) < 32 * 30)
        .sortBy(_.pixelDistanceCenter(building))
        .take(3)
        .map(worker => (worker, building))
    ).toMap
  }

  /** Four workers against each enemy who comes to kill them, unless together the enemies are too strong. */
  private def fighters(
      all: Vector[FriendlyUnitInfo],
      halls: Vector[FriendlyUnitInfo]
  ): mutable.Map[FriendlyUnitInfo, UnitInfo] = {
    val foes = With.units.enemy
      .filter(enemy =>
        enemy.visible
          && !enemy.flying
          && !enemy.unitClass.isBuilding
          && !enemy.cloaked
          && enemy.canAttackGround
          && halls.exists(_.pixelDistanceCenter(enemy) < 32 * 9)
      )
      .toVector
    val fighting = new mutable.HashMap[FriendlyUnitInfo, UnitInfo]
    if (foes.map(_.totalHealth).sum < all.size * 20) foes.foreach(foe =>
      all
        .filterNot(unit =>
          fighting.contains(unit) || unit.hitPoints < 20 || unit.bwapiUnit.isConstructing
        )
        .sortBy(_.pixelDistanceCenter(foe))
        .take(4)
        .foreach(fighting(_) = foe)
    )
    fighting
  }

  /** Three workers for each gas building, and the rest spread over the mineral patches near their town hall. */
  private def mine(
      unit: FriendlyUnitInfo,
      halls: Vector[FriendlyUnitInfo],
      patches: Vector[UnitInfo],
      gas: Vector[FriendlyUnitInfo]
  ): Unit = {
    val body = unit.bwapiUnit
    val hall = Maff.minBy(halls)(_.pixelDistanceCenter(unit))
    if (patch.get(unit).exists(mined => !gas.contains(mined) && !patches.contains(mined))) patch.remove(unit)
    gas
      .find(building =>
        hall.exists(_.pixelDistanceCenter(building) < 32 * 13)
          && patch.values.count(_ == building) < 3
          && !patch.get(unit).exists(gas.contains)
      )
      .foreach(patch(unit) = _)
    if (!patch.contains(unit)) hall.foreach(home =>
      Maff.minBy(patches.filter(_.pixelDistanceCenter(home) < 32 * 13))(field =>
        160 * patch.values.count(_ == field) + field.pixelDistanceCenter(home)
      ).foreach(patch(unit) = _)
    )

    def carrying = body.isCarryingMinerals || body.isCarryingGas
    def mining   = body.isGatheringMinerals || body.isGatheringGas
    patch.get(unit).foreach(mined =>
      unit.intend(this).setAction(new Once(
        if (
          body.isIdle
          || (!mining && !carrying)
          || gas.contains(mined) && body.isGatheringMinerals && !body.isCarryingMinerals
        ) {
          if (carrying) body.returnCargo()
          else body.gather(mined.bwapiUnit)
        }
      ))
    )
  }

  /** The list "build": one building at a time, by one worker. */
  private def build(order: StandingOrder, all: Vector[FriendlyUnitInfo]): Unit = {
    // A Supply Depot, a Pylon or an Overlord
    def supplies(kind: UnitType): Boolean = kind.supplyProvided >= 16 && !kind.isResourceDepot
    def exists(kind: UnitType): Boolean   = With.units.ours.exists(_.unitClass.bwapiType == kind)

    val self   = With.game.self
    val next   = built.getOrElse(order, 0)
    val supply = order.build.find { case (kind, _, _) =>
      supplies(kind) &&
      self.supplyTotal(kind.getRace) < 400 &&
      self.supplyTotal(kind.getRace) - self.supplyUsed(kind.getRace) <= 18 &&
      !With.units.ours.exists(unit => unit.unitClass.bwapiType == kind && !unit.complete)
    }
    val now = supply.orElse(order.build.filterNot { case (kind, _, _) => supplies(kind) }.lift(next))

    StandingOrder.wanted = now
      .filter { case (_, _, after) => builder.isEmpty && after.forall(exists) }
      .map(_._1)
      .filter(kind =>
        kind.requiredUnits.keySet.toArray(Array.empty[UnitType]).forall(required =>
          With.units.ours.exists(unit => unit.complete && unit.unitClass.bwapiType == required)
        )
      )

    now.foreach { case (kind, near, after) =>
      def count = With.units.ours.count(_.unitClass.bwapiType == kind)

      if (builder.exists(count > _.count)) {
        if (!supplies(kind)) built(order) = next + 1
        builder = None
        With.logger.debug(f"CAMPAIGN order: started $kind")
      } else if (builder.exists(who => !who.worker.alive || With.framesSince(who.since) > 24 * 15))
        builder = None
      else if (
        builder.isEmpty
        && after.forall(exists)
        && With.self.minerals >= kind.mineralPrice
        && With.self.gas >= kind.gasPrice
        && With.game.canMake(kind)
      )
        Maff.minBy(all.filter(unit =>
          unit.pixelDistanceCenter(near.center) < 32 * 30 && !unit.bwapiUnit.isConstructing
        ))(_.pixelDistanceCenter(near.center)).foreach(worker => {
          val place = choosePlace(kind, near, worker)
          builder = Some(Builder(worker, With.frame, count))
          site = place.map((kind, _))
          if (site.isEmpty) With.logger.debug(f"CAMPAIGN order: no place for $kind")
        })
    }

    // Said again until the worker is on its way
    for (who <- builder; (kind, place) <- site if who.worker.alive && !who.worker.bwapiUnit.isConstructing) {
      val body = who.worker.bwapiUnit
      who.worker.intend(this).setAction(new Once(if (!body.isConstructing) {
        val accepted = body.build(kind, place)
        if (!accepted)
          With.logger.debug(
            f"CAMPAIGN order: cannot build $kind at $place: ${whyRefused(body, kind, place)}"
          )
      }))
    }
  }

  private def choosePlace(kind: UnitType, near: Tile, worker: FriendlyUnitInfo): Option[TilePosition] = {
    val guess = if (kind.isRefinery) near.bwapi else With.game.getBuildLocation(kind, near.bwapi, 16)
    if (kind.isRefinery || guess != null && With.game.canBuildHere(guess, kind, worker.bwapiUnit, true))
      Option(guess)
    else nearestLegal(kind, near, worker)
  }

  /** The game's own search for a place also offers ground we have never seen, where the order to build is refused every
    * time. So take the nearest place where the order would be accepted from this worker now, off the mining ground.
    */
  private def nearestLegal(kind: UnitType, near: Tile, worker: FriendlyUnitInfo): Option[TilePosition] = {
    val width  = kind.tileWidth
    val height = kind.tileHeight

    def mining(tile: Tile): Boolean =
      tile.base.exists(base => base.townHallArea.contains(tile) || base.resourcePathTiles.contains(tile))

    (for (
      ring <- 0 to 16;
      x    <- -ring to ring;
      y    <- -ring to ring if Math.max(Math.abs(x), Math.abs(y)) == ring
    ) yield near.add(x, y)).view
      .filter(tile => tile.valid && tile.add(width, height).valid)
      .filter(tile => With.game.canBuildHere(tile.bwapi, kind, worker.bwapiUnit, true))
      .find(tile => !new TileRectangle(tile, width, height).tiles.exists(mining))
      .map(_.bwapi)
  }

  /** Which of the checks behind a refused order to build failed, in the order the game's interface makes them. */
  private def whyRefused(body: bwapi.Unit, kind: UnitType, at: TilePosition): String = Vector(
    (!body.canCommand, "the worker takes no orders"),
    (!body.canBuild(false), f"the worker is busy (${body.getOrder})"),
    (!With.game.self.isUnitAvailable(kind), "the mission forbids it"),
    (With.self.minerals < kind.mineralPrice, f"minerals ${With.self.minerals}"),
    (With.self.gas < kind.gasPrice, f"gas ${With.self.gas}"),
    (!With.game.canMake(kind, body), "cannot be made (something it needs is missing)"),
    (!With.game.canBuildHere(at, kind, body, false), "the place is not free"),
    (!With.game.canBuildHere(at, kind, body, true), "the place has not been seen")
  ).filter(_._1).map(_._2).headOption.getOrElse("no check failed")

  /** One command, not repeated for a while. */
  private class Once(command: => Unit) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (With.framesSince(commandedAt.getOrElse(unit, -1000)) > 16) {
        commandedAt(unit) = With.frame
        command
      }
  }

  //////////////////////
  // Nuclear missiles //
  //////////////////////

  private def missiles: Int = With.units.ours.count(unit =>
    unit.unitClass.bwapiType == UnitType.Terran_Nuclear_Silo && unit.bwapiUnit.hasNuke
  )

  /** When a missile was last called down. */
  private var called = -10000

  private def nuke(order: StandingOrder, all: Vector[FriendlyUnitInfo], target: Option[UnitInfo]): Unit = {
    val friends = strikers.filter(_.alive).toVector
    val goal    = target.map(_.pixel).orElse(order.route.lastOption.map(_.center))
    all.foreach(ghost => ghost.intend(this).setAction(nukeAction(order, ghost, friends, goal, target)))
    if (With.framesSince(told.getOrElse(order, -1000)) > 60 && (friends.nonEmpty || called > 0)) {
      told(order) = With.frame
      val who = all.map(unit =>
        f"${unit.unitClass} ${unit.tile} ${unit.hitPoints} ${unit.order} " +
          f"${if (unit.cloaked) "cloaked" else ""} ${unit.energy}"
      )
      With.logger.debug(
        f"CAMPAIGN order: missiles $missiles, " + who.mkString("; ") +
          target.map(enemy => f" | target ${enemy.hitPoints}").getOrElse("")
      )
    }
  }

  private def nukeAction(
      order: StandingOrder,
      ghost: FriendlyUnitInfo,
      friends: Vector[FriendlyUnitInfo],
      goal: Option[Pixel],
      target: Option[UnitInfo]
  ): Action = {
    val body    = ghost.bwapiUnit
    val calling = body.getOrder.toString.startsWith("Nuke")
    val muster  = order.muster.map(_.center).getOrElse(ghost.pixel)
    // Five friends stand between him and the enemy
    val safe = goal.exists(pixel =>
      friends.count(_.pixelDistanceCenter(pixel) < ghost.pixelDistanceCenter(pixel) - 32) >= 5
    )
    val foes = With.units.enemy.exists(enemy =>
      enemy.visible && enemy.canAttackGround && enemy.pixelDistanceCenter(ghost) < 32 * 14
    )
    if (
      foes
      && !ghost.cloaked
      && ghost.energy > 30
      && With.self.hasTech(Techs.get(TechType.Personnel_Cloaking))
    ) new Once(body.cloak())
    else if (calling) new Once(())
    else if (safe && missiles > 0 && goal.isDefined) {
      // The missile does full damage four tiles around: aim three tiles short of its edge
      val aim = goal.get.project(ghost.pixel, 32 * 5)
      if (target.exists(_.pixelDistanceCenter(ghost) < 32 * 17) && With.framesSince(called) > 24 * 20)
        new Once({
          called = With.frame
          val accepted = body.useTech(TechType.Nuclear_Strike, aim.bwapi)
          With.logger.debug(
            f"CAMPAIGN order: nuclear strike from ${ghost.tile} at ${aim.tile}: accepted $accepted"
          )
        })
      else if (With.framesSince(called) > 24 * 20)
        new Walk(friends.minBy(_.pixelDistanceCenter(ghost)).pixel, near = 32 * 2)
      else new Walk(ghost.pixel)
    } else new Walk(
      if (friends.size >= 5 && missiles > 0) friends.minBy(_.pixelDistanceCenter(ghost)).pixel
      else muster,
      near = 32 * 4
    )
  }

  /////////////
  // Actions //
  /////////////

  private def go(unit: FriendlyUnitInfo, to: Pixel): Unit = {
    val body = unit.bwapiUnit
    if (
      body.getOrder != Doing.Move
      || body.getTargetPosition.getDistance(to.bwapi) > 8
      || body.isStuck
    ) body.move(to.bwapi)
  }

  private class Walk(to: Pixel, near: Int = 48) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (unit.pixelDistanceCenter(to) > near) go(unit, to)
      else if (unit.bwapiUnit.getOrder != Doing.HoldPosition) unit.bwapiUnit.holdPosition()
  }

  /** Stand exactly there: a step to the side may be in sight of a detector. */
  private class Strike(target: Option[UnitInfo], spot: Option[Pixel]) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit = {
      val body = unit.bwapiUnit
      if (
        spot.exists(_.pixelDistance(unit.pixel) > 6)
        && !target.exists(enemy =>
          unit.pixelDistanceCenter(spot.get) < 48 && body.isInWeaponRange(enemy.bwapiUnit)
        )
      ) go(unit, spot.get)
      else target.foreach(enemy =>
        if (!enemy.visible) go(unit, enemy.pixel)
        else if (body.getOrderTarget != enemy.bwapiUnit || body.isIdle) body.attack(enemy.bwapiUnit)
      )
    }
  }

  /** Attack this enemy, or go on with the one at hand. */
  private class Fight(foe: UnitInfo) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit = {
      val body = unit.bwapiUnit
      // Stay with one until it is dead or gone: changing over wastes the blow
      val now = Option(body.getOrderTarget).filter(enemy =>
        enemy.exists
          && enemy.getPlayer.isEnemy(With.game.self)
          && !enemy.getType.isWorker
          && (enemy.getType.canAttack || enemy.getType.isBuilding)
          && !enemy.isFlying
          && body.getDistance(enemy) < 48
      )
      if (now.isEmpty && With.framesSince(commandedAt.getOrElse(unit, -1000)) > 8) {
        commandedAt(unit) = With.frame
        body.attack(foe.bwapiUnit)
      }
    }
  }

  /** Fight whoever is near this place. */
  private class Guard(around: Pixel) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit = {
      val body = unit.bwapiUnit
      // Those who shoot and move are a danger; what stands still is not worth the time unless it shoots at us too
      val foe = Maff.minBy(With.units.enemy.filter(enemy =>
        enemy.visible
          && !enemy.flying
          && !enemy.invincible
          && enemy.canAttackGround
          && !enemy.unitClass.isWorker
          && enemy.pixelDistanceCenter(unit) < 32 * 8
      ))(_.pixelDistanceEdge(unit))
      if (foe.isDefined) {
        if (
          body.getOrderTarget != foe.get.bwapiUnit
          && (!body.isAttackFrame)
          && With.framesSince(commandedAt.getOrElse(unit, -1000)) > 12
        ) {
          commandedAt(unit) = With.frame
          body.attack(foe.get.bwapiUnit)
        }
      } else if (unit.pixelDistanceCenter(around) > 32 * 5) go(unit, around)
      else if (body.isIdle) body.attack(around.bwapi)
    }
  }

  /** Get into the nearest Bunker with room, else hold position. */
  private object Garrison extends Action {
    private val sentAt = new mutable.HashMap[FriendlyUnitInfo, Int]

    override protected def perform(unit: FriendlyUnitInfo): Unit = {
      val body = unit.bwapiUnit
      val room = With.units.ours
        .filter(bunker =>
          bunker.complete
            && bunker.unitClass.bwapiType == UnitType.Terran_Bunker
            && bunker.bwapiUnit.getLoadedUnits.size < 4
            && bunker.pixelDistanceCenter(unit) < 32 * 40
        )
        .toVector
      if (room.isEmpty) { if (body.getOrder != Doing.HoldPosition) body.holdPosition() }
      else if (With.framesSince(sentAt.getOrElse(unit, -1000)) > 48) {
        sentAt(unit) = With.frame
        body.rightClick(Maff.minBy(room)(_.pixelDistanceCenter(unit)).get.bwapiUnit)
      }
    }
  }
}
