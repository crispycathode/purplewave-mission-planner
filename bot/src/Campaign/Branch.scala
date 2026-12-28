package Campaign

import Lifecycle.With
import Performance.Repeatable
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** Changes from a given frame on: "branches" in campaign.json, a list of {"at": FRAME, "seed": S, "plan": {option:
  * value}}.
  *
  * With play.py --repeat a game is the same up to that frame every time, so this does what loading a saved game would
  * do, and the whole is still one unbroken game. The options are written into the plan the game began with; null takes
  * one out.
  *
  * @param plan    the plan of this game, which is changed in place
  *
  * @param changed called after each change of the plan
  */
class Branch(branches: Json, plan: Json, changed: () => Unit) {
  private val waiting =
    mutable.Queue(branches.asJsonList.asScala.sortBy(_.at("at").asInteger.intValue): _*)

  def onFrame(): Unit = while (waiting.headOption.exists(_.at("at").asInteger <= With.frame)) {
    val branch = waiting.dequeue()
    Option(branch.at("seed")).foreach(seed => Repeatable.reseed(seed.asLong))
    Option(branch.at("plan")).foreach(_.asJsonMap.asScala.foreach { case (option, value) =>
      if (value.isNull) plan.delAt(option) else plan.set(option, value)
    })
    if (branch.has("plan")) changed()
    With.logger.debug(s"CAMPAIGN branch at ${With.frame}: $branch")
  }
}
