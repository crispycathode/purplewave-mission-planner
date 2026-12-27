package Campaign

import Lifecycle.With
import Performance.Repeatable
import bwapi.CommandGate

import java.io.{File, FileWriter, PrintWriter}
import scala.collection.mutable
import scala.io.Source

/** Everything the bot sends to the game, by frame, in /out/tape.txt; and an earlier game's tape played back up to
  * a given frame.
  *
  * While a tape plays, the bot looks on: it thinks once in 24 frames, and all the time just before it takes over,
  * so that it knows what it would know, but what it sends is dropped. The game is the same as when it did all the
  * thinking, and far faster.
  *
  * A line of a tape is: frame, how often that frame came before, "u" for a unit command or "c" for a game command,
  * and the numbers of the command.
  */
object Tape {
  private var until: Int = 0
  private var last: Int  = -1

  /** How often this frame has come before: while the game is paused the same frame comes many times. */
  private var nth: Int = 0

  private var writer: Option[PrintWriter] = None

  /** What is still to be played: (frame, nth) -> [(unit command, numbers)] */
  private val lines = new mutable.HashMap[(Int, Int), mutable.ArrayBuffer[(Boolean, Array[Int])]]

  /** Whether the game is still following an earlier tape. */
  def playing: Boolean = last < until

  /** Whether the bot itself is to work on this frame. */
  def thinking: Boolean = !playing || last % 24 == 0 || last >= until - 48

  /** @param playUntil the frame on which the bot takes over; 0 to play no tape */
  def onStart(playUntil: Int): Unit = {
    until = playUntil
    last = -1
    nth = 0
    lines.clear()
    writer.foreach(_.close())
    writer = None

    if (until > 0) {
      val source = Source.fromFile(new File("Z:/read/tape.txt"))
      source.getLines.map(_.split(' ')).filter(_.length > 5).foreach(line =>
        if (line(0).toInt < until)
          lines.getOrElseUpdate((line(0).toInt, line(1).toInt), new mutable.ArrayBuffer) +=
            ((line(2) == "u", line.drop(3).map(_.toInt)))
      )
      source.close()
    }
    if (Repeatable.on && new File("Z:/out").isDirectory)
      writer = Some(new PrintWriter(new FileWriter("Z:/out/tape.txt")))
    CommandGate.tape = new CommandGate.Tape {
      override def sent(unit: Boolean, numbers: Int*): Boolean = {
        if (!playing) write(unit, numbers)
        !playing
      }
    }
  }

  private def write(unit: Boolean, numbers: Seq[Int]): Unit =
    writer.foreach(_.println(f"$last $nth ${if (unit) "u" else "c"} ${numbers.mkString(" ")}"))

  /** To be called at the start of every frame. What the limits of this game refuse is not sent, though the earlier
    * game did send it.
    */
  def onFrame(): Unit = {
    writer.foreach(_.flush())
    val frame = With.game.getFrameCount
    if (frame == last) nth += 1
    else { last = frame; nth = 0 }
    if (playing) lines.remove((last, nth)).foreach(_.foreach { case (unit, numbers) =>
      write(unit, numbers)
      CommandGate.send(With.game, unit, numbers, Campaign.judgeOfTapes)
    })
  }
}
