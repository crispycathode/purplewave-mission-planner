package Performance.TaskQueue

import Lifecycle.With
import Performance.Tasks.TimedTask
import Performance.Timer

/**
  * Runs a group of tasks to be performed in order, and resumed when time expires
  */
class TaskQueueSerial(val tasks: TimedTask*) extends TimedTask {
  def this(name: String, t: TimedTask*) {
    this(t: _*)
    withName(name)
  }

  withAlwaysSafe(true)

  private var index: Int = 0

  override def isComplete: Boolean = framesSinceRunning < 1 && index == 0

  override def onRun(budgetMs: Long): Unit = {
    val timer = new Timer(budgetMs)
    var proceed = true
    // A due queue is run with whatever is left of the frame, and that is often nothing: it would then do nothing and still count as run,
    // and a big army would stand without orders for minutes. In a mission, where nobody counts slow frames, each run does one task at least.
    var owed = Campaign.Campaign.active && ! With.self.isProtoss
    while (proceed) {
      if (timer.redLight && ! owed) {
        proceed = false
      } else if (index >= tasks.length) {
        // We have reached the end of the task queue.
        // Start from the beginning next time.
        proceed = false
        index = 0
      } else {
        val task = tasks(index)
        proceed = owed || task.safeToRun(timer.remaining)
        owed = false
        if (proceed) {
          task.run(timer.remaining)
          if (task.isComplete) {
            index += 1
          } else {
            // The task isn't complete,
            // but refused to keep running,
            // presumably because it exited for performance safety.
            // so we'll have to revisit it next time.
            proceed = false
          }
        }
      }
    }
  }
}
