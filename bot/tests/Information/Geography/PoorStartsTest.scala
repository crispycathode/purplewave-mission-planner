package Information.Geography

import Information.Geography.Calculations.FindBases
import Lifecycle.With
import Mathematics.Points.Tile

object PoorStartsTest extends App {
  With.mapTileWidth = 128
  With.mapTileHeight = 128
  With.mapTileArea = 128 * 128
  val a = Tile(10, 10)
  val b = Tile(100, 100)

  assert(FindBases.neededStarts(Seq(a), Seq(a)) == Seq(a), "The only start stays a base, however poor: without any main the geography cannot be built")
  assert(FindBases.neededStarts(Seq(a, b), Seq(a, b)) == Seq(a, b), "So it is when all of several are poor")
  assert(FindBases.neededStarts(Seq(a, b), Seq(a)).isEmpty, "A poor start is no base while another start is")
  assert(FindBases.neededStarts(Seq(a, b), Seq.empty).isEmpty, "Rich starts need no help")
  println("PoorStartsTest passed")
}
