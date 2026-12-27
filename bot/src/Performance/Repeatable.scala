package Performance

import scala.util.Random

/** The same seed, jar and plan give the same game: on with -Dpurplerepeat=SEED, and off otherwise.
  *
  * The bot shares out its thinking by the clock, so that a busy machine changes what it does. Here every look at
  * the clock moves it on by a fixed step instead (-Dpurplestep, in nanoseconds), which bounds the thinking done
  * in a frame by its amount and not its time.
  */
object Repeatable {
  val seed: Option[Long] = Option(System.getProperty("purplerepeat")).map(_.toLong)
  val on: Boolean        = seed.isDefined

  private var step: Long  = Option(System.getProperty("purplestep")).map(_.toLong).getOrElse(0L)
  private var nanos: Long = 0

  lazy val random: java.util.Random = new java.util.Random(seed.getOrElse(0L))
  seed.foreach(Random.setSeed)

  /** Another game from here on: other random numbers, and a clock up to a tenth faster or slower, so that the
    * thinking is shared out differently.
    */
  def reseed(to: Long): Unit = {
    random.setSeed(to)
    Random.setSeed(to)
    step = step * (90 + new java.util.Random(to * 7919).nextInt(21)) / 100
  }

  /** To be used in place of System.nanoTime. */
  def nanoTime: Long = if (on) { nanos += step; nanos }
  else System.nanoTime
}
