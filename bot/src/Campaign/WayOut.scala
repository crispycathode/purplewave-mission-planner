package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.Tile
import ProxyBwapi.UnitClasses.UnitClass
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Production.ProduceBuilding

import scala.collection.mutable

/** Says whether a building in this place would shut a Dragoon in, or a part of our base off, from the rest of the map.
  *
  * Once ten of an army's 25 Dragoons stood behind our own Gateways and Cannons for the rest of the game. The map is
  * counted in the game's walk cells of 8 pixels, four to a tile each way; a Dragoon needs five of them each way.
  */
object WayOut {

  /** What stood and was ordered when `before` and `known` were worked out. */
  private var signature: Int = 0

  /** The cells a Dragoon can reach now, without any new building. */
  private var before: Array[Boolean] = Array.empty

  /** The answers so far, which hold until a building comes or goes. */
  private val known = new mutable.HashMap[(Tile, UnitClass), Boolean]

  /** The cells where the ground can be walked on, whatever stands there. */
  private var land: Array[Boolean] = Array.empty

  /** The far end of the map, from which everything is reached. */
  private var source: Option[Tile] = None
  private var askedAt, floods      = 0

  private def width: Int  = 4 * With.mapTileWidth
  private def height: Int = 4 * With.mapTileHeight

  def reset(): Unit = {
    signature = 0
    before = Array.empty
    known.clear()
    land = Array.empty
    source = None
    askedAt = 0
    floods = 0
  }

  private def buildings: Iterable[FriendlyUnitInfo] =
    With.units.ours.filter(unit => unit.unitClass.isBuilding && !unit.flying)

  /** Ordered from a Probe that is on its way: two such could close a gap between them. */
  private def ordered: Seq[(Tile, UnitClass)] = With.tactics.produce.queue.view.collect {
    case production: ProduceBuilding
        if production.trainee.isEmpty
          && production.orderedTile.isDefined
          && production.orderedTile == production.desiredTile =>
      (production.orderedTile.get, production.buildingClass)
  }.toVector

  /** Some places went unexamined in this frame, so that finding none does not mean there is none. */
  def spent: Boolean = askedAt == With.frame && floods >= 6

  /** Whether this building must not stand there. Each new place costs a search of the whole map. Beyond `most` of them in
    * a frame the answer is no place, for now; what is known stays known, so that asking again gets further.
    */
  def shutsIn(tile: Tile, building: UnitClass, most: Int = 6): Boolean = (
    Campaign.active
      && !building.isGas
      && !building.isTownHall
      && !roomy(tile, building)
      && {
        refresh()
        if (askedAt != With.frame) {
          askedAt = With.frame
          floods = 0
        }
        if (!known.contains((tile, building)) && floods >= most) true
        else known.getOrElseUpdate((tile, building), examine(tile, building))
      }
  )

  /** Starts afresh if our buildings are no longer those that the answers were for. */
  private def refresh(): Unit = {
    val now = (buildings.map(unit => (unit.id, unit.tileTopLeft)).toSet, ordered.toSet).hashCode
    if (now != signature || before.isEmpty) {
      if (land.isEmpty) {
        land = Array.tabulate(width * height)(i => With.game.isWalkable(i % width, i / width))
        val home = With.geography.home
        source = Maff.maxBy(
          With.geography.zones
            .map(_.heart.walkableTile)
            .filter(tile => home.walkableTile.groundPixels(tile) < 32 * 1000)
        )(tile => home.walkableTile.groundPixels(tile))
      }
      signature = now
      known.clear()
      before = reach(None)
    }
  }

  /** Whether more than four tiles of ground would be lost, besides those under and close around the building. */
  private def examine(tile: Tile, building: UnitClass): Boolean = {
    floods += 1
    val after = reach(Some((tile, building)))

    def besideBuilding(x: Int, y: Int): Boolean = (
      x >= 4 * tile.x - 3
        && x <
        4 *
        (tile.x + building.tileWidth) + 3
        && y >= 4 * tile.y - 3
        && y <
        4 *
        (tile.y + building.tileHeight) + 3
    )
    var lost, y = 0
    while (y < height) {
      var x = 0
      while (x < width) {
        if (before(x + y * width) && !after(x + y * width) && !besideBuilding(x, y)) lost += 1
        x += 1
      }
      y += 1
    }
    if (lost > 64)
      With.logger.debug(f"CAMPAIGN no $building at $tile: it would shut off ${lost / 16} tiles")
    lost > 64
  }

  /** With two free tiles all round, whoever came past before still does. */
  private def roomy(tile: Tile, building: UnitClass): Boolean =
    (for (x <- -2 to building.tileWidth + 1; y <- -2 to building.tileHeight + 1) yield tile.add(x, y))
      .forall(near =>
        near.valid
          && With.grids.walkable.get(near)
          && !near.units.exists(unit => unit.unitClass.isBuilding && !unit.flying)
      )

  /** The cells where a Dragoon can stand and which it can walk to from the far end of the map.
    *
    * @param extra a building to add to those that stand and those that are ordered
    */
  private def reach(extra: Option[(Tile, UnitClass)]): Array[Boolean] = {
    // Sizes, read once: this runs through the whole map
    val w    = width
    val h    = height
    val free = land.clone()

    def block(centreX: Int, centreY: Int, kind: UnitClass): Unit = {
      val left   = Math.max(0, (centreX - kind.dimensionLeft) / 8)
      val right  = Math.min(w - 1, (centreX + kind.dimensionRightInclusive) / 8)
      val top    = Math.max(0, (centreY - kind.dimensionUp) / 8)
      val bottom = Math.min(h - 1, (centreY + kind.dimensionDownInclusive) / 8)
      for (y <- top to bottom; x <- left to right) free(x + y * w) = false
    }
    buildings.foreach(unit => block(unit.pixel.x, unit.pixel.y, unit.unitClass))
    (ordered ++ extra).foreach { case (tile, kind) =>
      block(32 * tile.x + 16 * kind.tileWidth, 32 * tile.y + 16 * kind.tileHeight, kind)
    }

    /** Whether the five by five cells around this one are free. */
    def fits(x: Int, y: Int): Boolean = x >= 2 && y >= 2 && x < w - 2 && y < h - 2 && {
      var ok = true
      var dy = -2
      while (ok && dy <= 2) {
        val i = x + (y + dy) * w
        ok = free(i - 2) && free(i - 1) && free(i) && free(i + 1) && free(i + 2)
        dy += 1
      }
      ok
    }

    val seen      = new Array[Boolean](w * h)
    val queue     = new Array[Int](w * h)
    var read, end = 0

    def visit(x: Int, y: Int): Unit = {
      val i = x + y * w
      if (x >= 0 && y >= 0 && x < w && y < h && !seen(i) && fits(x, y)) {
        seen(i) = true
        queue(end) = i
        end += 1
      }
    }

    // Start from the first cell near the source where a Dragoon can stand
    source.foreach(tile =>
      for (dx <- -6 to 6; dy <- -6 to 6 if end == 0) visit(4 * tile.x + 2 + dx, 4 * tile.y + 2 + dy)
    )
    while (read < end) {
      val x = queue(read) % w
      val y = queue(read) / w
      read += 1
      visit(x + 1, y)
      visit(x - 1, y)
      visit(x, y + 1)
      visit(x, y - 1)
    }
    seen
  }
}
