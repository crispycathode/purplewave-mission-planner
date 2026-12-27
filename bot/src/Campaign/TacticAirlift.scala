package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile, TileRectangle}
import Micro.Actions.Action
import Micro.Agency.Commander
import ProxyBwapi.Races.Protoss
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Tactics.Tactic

import scala.collection.mutable

/** Carry these units along this route, which starts at the loading place and ends at the landing place.
  *
  * With decoys, one Shuttle carries everybody and that many others fly ahead of it, full of guards, to draw fire and
  * hold the place.
  *
  * @param zone   where people must be set down, if not simply at the end of the route
  * @param guards who fills the decoys
  */
case class Airlift(
    passengers: Seq[FriendlyUnitInfo],
    route: Vector[Pixel],
    decoys: Int = 0,
    zone: Option[TileRectangle] = None,
    guards: Seq[FriendlyUnitInfo] = Seq.empty
)

/** Carries out the blackboard airlift with every Shuttle we have. Its units are kept out of squads by
  * MissionPlanner.keepOut.
  */
class TacticAirlift extends Tactic {
  private def lift: Option[Airlift] = With.blackboard.airlift()

  private def shuttles: Vector[FriendlyUnitInfo] =
    With.units.ours.filter(unit => Protoss.Shuttle(unit) && unit.complete).toVector

  override def units: Seq[FriendlyUnitInfo] =
    lift.map(now => now.passengers ++ now.guards ++ shuttles).getOrElse(Seq.empty)

  /** Shuttles that are full, and on the way until empty. */
  private val flying = new mutable.HashSet[FriendlyUnitInfo]

  /** Which Shuttle each passenger is to board. */
  private val seats = new mutable.HashMap[FriendlyUnitInfo, FriendlyUnitInfo]

  private var logged = 0

  /** Which escorting Shuttle each guard is to board. */
  private val berths = new mutable.HashMap[FriendlyUnitInfo, FriendlyUnitInfo]

  /** With decoys, the one Shuttle that carries the passengers. */
  private var carrier: Option[FriendlyUnitInfo] = None
  private var departed                          = false

  /** When each Shuttle last set somebody down. */
  private val unloaded = new mutable.HashMap[FriendlyUnitInfo, Int]

  /** The nearest point of the route. */
  private def along(airlift: Airlift, shuttle: FriendlyUnitInfo): Int =
    airlift.route.indices.minBy(i => shuttle.pixelDistanceCenter(airlift.route(i)))

  private def space(units: Iterable[FriendlyUnitInfo]): Int =
    units.toVector.map(_.unitClass.spaceRequired).sum

  override def launch(): Unit = lift.foreach(airlift => {
    if (With.framesSince(logged) >= 72) shuttles.foreach(shuttle => {
      logged = With.frame
      logState(shuttle)
    })

    val waiting = airlift.passengers.filterNot(_.loaded)
    // Nobody picks up the caster before the spells are cast
    val conjurer =
      if (airlift.decoys > 0 && !departed && shuttles.count(fake) < 4) waiting.find(conjures) else None
    seats --= conjurer
    seats --=
      seats.keys
        .filterNot(passenger => passenger.alive && waiting.contains(passenger) && seats(passenger).alive)
        .toVector
    flying --= flying.filterNot(shuttle => shuttle.alive && shuttle.loadedUnits.nonEmpty).toVector
    if (airlift.decoys > 0 && !carrier.exists(_.alive)) {
      carrier = Maff.minBy(shuttles.filterNot(fake))(shuttle => (-shuttle.loadedUnits.size, shuttle.id))
      departed = false
    }
    if (airlift.decoys > 0) sendEscorts(airlift, waiting)

    (if (airlift.decoys > 0) carrier.toVector else shuttles).foreach(shuttle => {
      val home = shuttle.pixelDistanceCenter(airlift.route.head) < 32 * 12

      def used = shuttle.loadedUnits.map(_.unitClass.spaceRequired).sum +
        seats.toVector.filter(_._2 == shuttle).map(_._1.unitClass.spaceRequired).sum

      if (!flying(shuttle) && home) waiting
        .filterNot(passenger => seats.contains(passenger) || conjurer.contains(passenger))
        .sortBy(_.pixelDistanceCenter(shuttle))
        .foreach(passenger =>
          if (used + passenger.unitClass.spaceRequired <= shuttle.unitClass.spaceProvided)
            seats(passenger) = shuttle
        )
      if (
        shuttle.loadedUnits.nonEmpty
        && !seats.values.exists(_ == shuttle)
        && (airlift.decoys == 0 || waiting.isEmpty)
      ) flying += shuttle
      shuttle.intend(this).setAction(new Fly(airlift, flying(shuttle)))
    })
    conjurer.foreach(caster =>
      carrier.foreach(shuttle =>
        caster.intend(this).setTerminus(airlift.route.head).setAction(new Conjure(shuttle))
      )
    )
    waiting.filterNot(conjurer.contains).foreach(passenger =>
      passenger.intend(this)
        .setTerminus(airlift.route.head)
        .setAction(new Board(airlift, seats.get(passenger)))
    )
  })

  private def logState(shuttle: FriendlyUnitInfo): Unit = {
    val foes = With.units.enemy
      .filter(enemy => enemy.visible && enemy.pixelDistanceCenter(shuttle) < 32 * 10)
      .map(enemy => enemy.unitClass + " " + enemy.tile)
      .take(5)
      .mkString(", ")
    val coming = seats
      .filter(_._2 == shuttle)
      .keys
      .map(unit => f"${unit.unitClass} ${unit.tile} ${unit.order} ready ${unit.ready}")
      .mkString("; ")
    With.logger.debug(
      f"CAMPAIGN shuttle ${shuttle.tile} ${shuttle.order} " +
        f"health ${shuttle.hitPoints}+${shuttle.shieldPoints} foes $foes " +
        f"carries ${shuttle.loadedUnits.size} flying ${flying(shuttle)} seats $coming"
    )
  }

  /** Fills the Shuttles that fly ahead with guards, and sends them off once everyone is aboard. */
  private def sendEscorts(airlift: Airlift, waiting: Seq[FriendlyUnitInfo]): Unit = {
    val ahead = shuttles.filterNot(carrier.contains).sortBy(_.id)
    val here  = airlift.guards.filterNot(_.loaded)
    berths --=
      berths.keys
        .filterNot(guard => guard.alive && here.contains(guard) && berths(guard).alive)
        .toVector

    def taken(shuttle: FriendlyUnitInfo): Int =
      space(shuttle.loadedUnits) + space(berths.filter(_._2 == shuttle).keys)

    if (!departed) ahead.filterNot(fake).foreach(shuttle =>
      here
        .filterNot(berths.contains)
        .sortBy(_.pixelDistanceCenter(airlift.route.head))
        .foreach(guard =>
          if (taken(shuttle) + guard.unitClass.spaceRequired <= shuttle.unitClass.spaceProvided)
            berths(guard) = shuttle
        )
    )
    // They leave once everyone is aboard, and need not come back
    val ready = ahead.count(shuttle =>
      fake(shuttle) || space(shuttle.loadedUnits) >= shuttle.unitClass.spaceProvided
    )
    if (!departed && waiting.isEmpty && ready >= airlift.decoys) {
      departed = true
      With.logger.debug(
        f"CAMPAIGN airlift sets out: ${ahead.size} escorts, ${ahead.count(fake)} of them false"
      )
    }
    ahead.foreach(shuttle =>
      shuttle.intend(this).setAction(
        if (departed && (fake(shuttle) || shuttle.loadedUnits.nonEmpty)) new Lure(airlift)
        else new Load(airlift, berths.filter(_._2 == shuttle).keys.toVector)
      )
    )
    if (!departed) here.foreach(guard =>
      guard.intend(this)
        .setTerminus(airlift.route.head)
        .setAction(new Board(airlift, berths.get(guard)))
    )
  }

  // False Shuttles draw as much fire as real ones and cost only energy. Heroes know the spell without research.

  private var casts  = 0
  private var castAt = -1000

  private def fake(shuttle: FriendlyUnitInfo): Boolean = shuttle.bwapiUnit.isHallucination

  private def conjures(unit: FriendlyUnitInfo): Boolean = (
    unit.energy >= 100
      && casts < 12
      && (unit.unitClass.isHero || With.self.hasTech(Protoss.Hallucination))
      && unit.bwapiUnit.getType.abilities.contains(bwapi.TechType.Hallucination)
  )

  /** The caster makes false copies of the Shuttle. */
  private class Conjure(shuttle: FriendlyUnitInfo) extends Action {
    override protected def perform(caster: FriendlyUnitInfo): Unit =
      if (caster.pixelDistanceCenter(shuttle) > 32 * 6) {
        caster.agent.decision.set(shuttle.pixel)
        Commander.move(caster)
      } else if (With.framesSince(castAt) > 48) {
        castAt = With.frame
        casts += 1
        val sent = caster.bwapiUnit.useTech(bwapi.TechType.Hallucination, shuttle.bwapiUnit)
        With.logger.debug(
          f"CAMPAIGN hallucination on ${shuttle.tile}: accepted $sent, energy ${caster.energy}, " +
            f"Shuttles ${shuttles.size}"
        )
      }
  }

  /** A Shuttle with passengers flies out and sets them down, or comes home and picks up those who have a seat in it. */
  private class Fly(airlift: Airlift, outward: Boolean) extends Action {
    override protected def perform(shuttle: FriendlyUnitInfo): Unit = {
      val route = if (outward) airlift.route else airlift.route.reverse
      if (outward && landed(airlift, shuttle)) {
        unload(airlift, shuttle)
      } else if (!outward && shuttle.pixelDistanceCenter(route.last) < 32 * 4) {
        Maff.minBy(seats.filter(_._2 == shuttle).keys)(_.pixelDistanceCenter(shuttle))
          .foreach(Commander.rightClick(shuttle, _))
      } else {
        // Head a few steps past the nearest point of the route
        val at = route.indices.minBy(i => shuttle.pixelDistanceCenter(route(i)))
        // Stay behind the decoys while there are any, so that they are shot at first
        val leaders =
          if (airlift.decoys == 0) Vector.empty
          else shuttles.filterNot(carrier.contains).map(along(airlift, _))
        val wait = outward && airlift.decoys > 0 && (
          !departed || (
            leaders.nonEmpty
              && leaders.max < route.size - 4
              && leaders.max < at + (if (shuttles.exists(fake)) 3 else 9)
          )
        )
        shuttle.agent.decision.set(route(if (wait) at else Math.min(route.size - 1, at + 4)))
        Commander.move(shuttle)
      }
    }
  }

  private def landed(airlift: Airlift, shuttle: FriendlyUnitInfo): Boolean = airlift.zone
    .map(zone => zone.contains(shuttle.tile) && shuttle.tile.walkable)
    .getOrElse(shuttle.pixelDistanceCenter(airlift.route.last) < 32 * 3)

  /** For each Shuttle: how many are aboard, and since when. */
  private val aboard = new mutable.HashMap[FriendlyUnitInfo, (Int, Int)]

  private def unload(airlift: Airlift, shuttle: FriendlyUnitInfo): Unit = {
    val inside = airlift.zone.exists(zone => zone.contains(shuttle.tile)) && shuttle.tile.walkable
    if (!aboard.get(shuttle).exists(_._1 == shuttle.loadedUnits.size))
      aboard(shuttle) = (shuttle.loadedUnits.size, With.frame)
    val stuck = With.framesSince(aboard(shuttle)._2)

    // Over a cliff or a crowd nobody can get out: make for the most open ground there, and try again
    def openness(tile: Tile): Int =
      (for (x <- -2 to 2; y <- -2 to 2) yield tile.add(x, y)).count(near => near.valid && near.walkable)
    lazy val open = airlift.zone.flatMap(zone =>
      Maff.minBy(zone.tiles.filter(_.walkable))(tile =>
        (-openness(tile), tile.center.pixelDistance(shuttle.pixel))
      )
    )
    if (
      inside
      && stuck >= 20
      && stuck / 20 % 2 == 1
      && open.exists(_.center.pixelDistance(shuttle.pixel) > 24)
    ) {
      shuttle.agent.decision.set(open.get.center)
      Commander.move(shuttle)
    } else if (inside && shuttle.loadedUnits.nonEmpty) {
      // Setting people down one by one works on the move, and a refused order costs nothing. Heroes go first
      val sent = Maff.minBy(shuttle.loadedUnits)(passenger => (!passenger.unitClass.isHero, passenger.id))
        .exists(passenger => shuttle.bwapiUnit.unload(passenger.bwapiUnit))
      if (With.framesSince(unloaded.getOrElse(shuttle, -1000)) > 12) {
        unloaded(shuttle) = With.frame
        With.logger.debug(
          f"CAMPAIGN setting down ${shuttle.loadedUnits.size} at ${shuttle.tile}, order taken $sent, " +
            f"health ${shuttle.hitPoints}+${shuttle.shieldPoints}"
        )
      }
    } else if (With.framesSince(unloaded.getOrElse(shuttle, -1000)) > 72) {
      // Repeating this order starts the unloading afresh, so give it time
      unloaded(shuttle) = With.frame
      shuttle.bwapiUnit.unloadAll(airlift.route.last.bwapi)
    }
  }

  /** A decoy that is not full waits at the start of the route and takes its guards aboard. */
  private class Load(airlift: Airlift, guards: Seq[FriendlyUnitInfo]) extends Action {
    override protected def perform(shuttle: FriendlyUnitInfo): Unit =
      if (shuttle.pixelDistanceCenter(airlift.route.head) > 32 * 5) {
        shuttle.agent.decision.set(airlift.route(Math.max(0, along(airlift, shuttle) - 4)))
        Commander.move(shuttle)
      } else Maff.minBy(guards)(_.pixelDistanceCenter(shuttle)).foreach(Commander.rightClick(shuttle, _))
  }

  /** A decoy flies the route, ahead of the one with the passengers. */
  private class Lure(airlift: Airlift) extends Action {
    override protected def perform(shuttle: FriendlyUnitInfo): Unit =
      if (landed(airlift, shuttle)) unload(airlift, shuttle)
      else {
        val next = Math.min(airlift.route.size - 1, along(airlift, shuttle) + 4)
        shuttle.agent.decision.set(airlift.route(next))
        Commander.move(shuttle)
      }
  }

  /** Go to the start of the route, and into the Shuttle once it is there. */
  private class Board(airlift: Airlift, shuttle: Option[FriendlyUnitInfo]) extends Action {
    override protected def perform(passenger: FriendlyUnitInfo): Unit =
      if (shuttle.exists(_.pixelDistanceCenter(airlift.route.head) < 32 * 5))
        Commander.rightClick(passenger, shuttle.get)
      else if (passenger.pixelDistanceCenter(airlift.route.head) > 32 * 5) {
        passenger.agent.decision.set(airlift.route.head)
        Commander.move(passenger)
      }
  }
}

/** Finds where to land and how to fly there without passing anything that shoots at the air. */
object AirRoute {

  /** @param guns   the enemy's anti-air: where, and its range in tiles
    * @param within where to land. Without it, anywhere out of range of every gun from which the goal can be walked to
    */
  def find(
      from: Pixel,
      goal: Pixel,
      guns: Seq[(Tile, Int)],
      within: Option[TileRectangle] = None
  ): Option[Vector[Pixel]] = {
    val width        = With.mapTileWidth
    val height       = With.mapTileHeight
    val danger       = dangerMap(guns, width, height)
    val (cost, back) = cheapestWays(from.tile, danger, width, height)

    val sites = (0 until width * height)
      .filter(i => (within.isDefined || danger(i) == 0) && cost(i) < Double.MaxValue)
      .map(i => Tile(i % width, i / width))
      .filter(tile => within.forall(_.contains(tile)))
      .filter(tile => tile.adjacent9.forall(near => near.valid && near.walkable))
      .map(tile => (tile, tile.groundPixels(goal.walkableTile) / 32))
      .filter(_._2 < 1000)

    // On the edge of the wanted place a Shuttle drifts out of it between one passenger and the next, and stays longer
    // under fire
    def edges(tile: Tile): Int = within
      .map(zone =>
        Seq(
          tile.x == zone.startInclusive.x,
          tile.x == zone.endExclusive.x - 1,
          tile.y == zone.startInclusive.y,
          tile.y == zone.endExclusive.y - 1
        ).count(identity)
      )
      .getOrElse(0)

    Maff.minBy(sites) { case (tile, walk) => cost(tile.x + tile.y * width) + walk + 40 * edges(tile) }
      .map { case (site, walk) =>
        val path = new mutable.ArrayBuffer[Pixel]
        var i    = site.x + site.y * width
        while (i >= 0) {
          path += Tile(i % width, i / width).center
          i = back(i)
        }
        val passed = path.map(pixel => danger(pixel.tile.x + pixel.tile.y * width)).sum
        With.logger.debug(
          f"CAMPAIGN airlift from ${from.tile} to land at $site, ${path.size} tiles by air, " +
            f"$walk%.0f on foot to ${goal.tile}, danger passed $passed%.0f"
        )
        path.reverse.toVector
      }
  }

  /** How dangerous each tile is. Inside a gun's reach is far worse than near it: a tile of travel costs 100 there, 4 a
    * tile outside, 1 to 2 beyond.
    */
  private def dangerMap(guns: Seq[(Tile, Int)], width: Int, height: Int): Array[Double] = {
    val danger = new Array[Double](width * height)
    guns.foreach { case (gun, range) =>
      val reach = range + 3
      for (
        x <- Math.max(0, gun.x - reach) to Math.min(width - 1, gun.x + reach);
        y <- Math.max(0, gun.y - reach) to Math.min(height - 1, gun.y + reach)
      ) {
        val distance = Math.sqrt((x - gun.x) * (x - gun.x) + (y - gun.y) * (y - gun.y))
        // Reach is measured from edge to edge, so a gun two tiles wide hits a Shuttle whose middle is a tile and more
        // beyond its range
        val dx  = Math.max(0, Math.abs(x - gun.x) * 32 - 36)
        val dy  = Math.max(0, Math.abs(y - gun.y) * 32 - 32)
        val hit = dx * dx + dy * dy <= range * range * 32 * 32
        if (distance <= reach) danger(x + y * width) += (
          if (distance <= range + 0.7) 4.0
          else if (hit) 0.4
          else if (distance <= range + 2) 0.12
          else 0.04
        )
      }
    }
    danger
  }

  /** What it costs to fly to each tile, and the tile one comes from on the way there (-1 at the start). */
  private def cheapestWays(
      from: Tile,
      danger: Array[Double],
      width: Int,
      height: Int
  ): (Array[Double], Array[Int]) = {
    val cost  = Array.fill(width * height)(Double.MaxValue)
    val back  = Array.fill(width * height)(-1)
    val queue = mutable.PriorityQueue.empty[(Double, Int)](Ordering.by[(Double, Int), Double](-_._1))
    val start = from.x + from.y * width
    cost(start) = 0
    queue.enqueue((0.0, start))
    while (queue.nonEmpty) {
      val (sofar, i) = queue.dequeue()
      if (sofar <= cost(i)) for (dx <- -1 to 1; dy <- -1 to 1 if dx != 0 || dy != 0) {
        val x = i % width + dx
        val y = i / width + dy
        if (x >= 1 && y >= 1 && x < width - 1 && y < height - 1) {
          val j    = x + y * width
          val next = sofar + Math.sqrt(dx * dx + dy * dy) * (1 + 25 * danger(j))
          if (next < cost(j)) {
            cost(j) = next
            back(j) = i
            queue.enqueue((next, j))
          }
        }
      }
    }
    (cost, back)
  }
}
