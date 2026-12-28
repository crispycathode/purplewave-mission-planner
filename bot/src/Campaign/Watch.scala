package Campaign

import scala.collection.mutable

/** Looks at the bot's own thread ten times a second, and says where the time goes when the game is slow. With big
  * armies every frame can be slow, not only those few that the watchdog in Campaign reports.
  */
object Watch {
  private val seen = new mutable.HashMap[String, Int]
  private var on   = false

  /** Our own part of the stack, innermost first. */
  private def ours(trace: Array[StackTraceElement]): String =
    trace.filterNot(e =>
      Seq("scala.", "java.", "sun.", "jdk.", "bwapi.").exists(e.getClassName.startsWith) ||
        e.getClassName.contains("Lambda")
    ).take(
      5
    ).map(e => f"${e.getClassName.split('.').last}.${e.getMethodName}:${e.getLineNumber}").mkString(" < ")

  def start(): Unit = if (!on) {
    on = true
    val main    = Thread.currentThread
    val watcher = new Thread(
      () =>
        while (true) {
          Thread.sleep(100)
          val trace = main.getStackTrace
          if (trace.exists(_.getMethodName == "onFrame"))
            synchronized { val at = ours(trace); seen(at) = seen.getOrElse(at, 0) + 1 }
        },
      "watch"
    )
    watcher.setDaemon(true)
    watcher.start()
  }

  /** The six commonest places since the last call. */
  def told(): String = synchronized {
    val all = Math.max(1, seen.values.sum)
    val out = seen.toVector.sortBy(-_._2).take(6).map(s => f"${100 * s._2 / all}%% ${s._1}").mkString("; ")
    seen.clear()
    out
  }
}
