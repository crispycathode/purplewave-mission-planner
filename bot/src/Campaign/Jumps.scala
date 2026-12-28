package Campaign

import Mathematics.Points.{Pixel, Tile, TileRectangle}
import mjson.Json

import scala.collection.JavaConverters._

/** Teleporters: places where the mission's script takes whoever of ours steps in and sets him down elsewhere. They come
  * from "jumps" in the brief, [[x1, y1, x2, y2, toX, toY], ...] in tiles (x2 and y2 are just outside), which
  * tools/maps/brief.py reads from the triggers. The walking map knows nothing of them, so every way that needs one
  * looks shut.
  */
object Jumps {
  private var all: Vector[(TileRectangle, Tile)] = Vector.empty
  def read(brief: Json): Unit = all = Option(brief).flatMap(b => Option(b.at("jumps"))).filter(_.isArray).map(
    _.asJsonList.asScala.map(_.asJsonList.asScala.map(_.asInteger.intValue)).map(j =>
      (new TileRectangle(Tile(j(0), j(1)), Tile(j(2), j(3))), Tile(j(4), j(5)))
    ).toVector
  ).getOrElse(Vector.empty)
  def any: Boolean                                       = all.nonEmpty
  private def connected(from: Pixel, to: Pixel): Boolean = from.walkableTile.groundPixels(to.walkableTile) <
    32 * 1000

  /** Where to walk now to get from here to there: there, if one can, else the first teleporter of the way with the
    * fewest.
    */
  def toward(from: Pixel, to: Pixel): Pixel = if (all.isEmpty || connected(from, to)) to
  else {
    var reached = all.filter(j => connected(from, j._1.center)).sortBy(j =>
      from.groundPixels(j._1.center)
    ).map(j => (j, j))
    val seen = new scala.collection.mutable.HashSet[(TileRectangle, Tile)] ++ reached.map(_._2)
    while (reached.nonEmpty) {
      reached.find(r => connected(r._2._2.center, to)).foreach(r => return r._1._1.center)
      reached = reached.flatMap(r =>
        all.filter(j => !seen(j) && connected(r._2._2.center, j._1.center)).map(j => {
          seen += j
          (r._1, j)
        })
      )
    }
    to
  }

  /** The teleporter one steps into at `making` and that sets down near `next`. This cannot be told from our ground
    * distances: they leak through closed doors, so two halves of a map joined only by a teleporter can look joined on
    * foot, and a runner already taken across would still make for the way in.
    */
  private def by(making: Pixel, next: Pixel): Option[(TileRectangle, Tile)] =
    all.find(j => j._1.contains(making.tile) && j._2.center.pixelDistance(next) < 32 * 6)

  /** On a route of places to pass: whether this unit was just taken away from the one it was making for, and set down
    * near the next.
    */
  def passed(at: Pixel, making: Pixel, next: => Pixel): Boolean = any &&
    (by(making, next).exists(_._2.center.pixelDistance(at) < 32 * 10) ||
      !connected(at, making) && connected(at, next))

  /** Whether a place has to be stepped on, as the next one can only be reached by being taken there. */
  def waits(making: Pixel, next: => Pixel): Boolean = any &&
    (by(making, next).isDefined || !connected(making, next))
}
