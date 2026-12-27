package Campaign

import Lifecycle.With
import Mathematics.Points.Pixel
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}

import java.io.{FileWriter, PrintWriter}

/** What the bot has in mind, once a second, for films and tools: one JSON object a line in
  * bwapi-data/write/telemetry.jsonl. It only reads. A few failures turn it off for the rest of the game.
  */
object Telemetry {
  private var writer: Option[PrintWriter] = None
  private var failures: Int               = 0

  // Pieces of JSON

  private def quote(text: String): String =
    "\"" + text.replace("\\", "/").replace("\"", "'").filter(_ >= ' ') + "\""

  private def place(pixel: Pixel): String = s"[${pixel.x},${pixel.y}]"

  private def list(items: Iterable[String]): String = items.mkString("[", ",", "]")

  private def ids(units: Iterable[FriendlyUnitInfo]): String = list(units.map(_.id.toString))

  /** "Buildable 2 Gateway @ Req: ..." becomes "2 Gateway" */
  private def item(request: Any): String =
    quote(request.toString.stripPrefix("Buildable").split(" @ | after |\\(").head.trim)

  /** To be called at the end of each frame. */
  def onFrame(): Unit = if (failures < 5 && With.frame % 24 == 0) {
    try {
      if (With.frame == 0) {
        writer.foreach(_.close())
        writer = None
      }
      if (writer.isEmpty)
        writer = Some(new PrintWriter(new FileWriter(With.bwapiData.write + "telemetry.jsonl"), true))
      writer.foreach(_.println(line()))
    } catch {
      case e: Exception =>
        failures += 1
        With.logger.debug("CAMPAIGN telemetry failed: " + e)
    }
  }

  private def line(): String = {
    val blackboard = With.blackboard
    val troops     = With.units.ours
      .filter(unit => unit.complete && !unit.unitClass.isBuilding && !unit.unitClass.isWorker)
      .toVector
    val near   = troops.filter(_.battle.isDefined)
    val fields = Vector(
      "f"        -> With.frame.toString,
      "minerals" -> With.self.minerals.toString,
      "gas"      -> With.self.gas.toString,
      "supply"   -> s"[${With.self.supplyUsed200},${With.self.supplyTotal200}]",
      "status"   -> list(blackboard.lastStatus.map(quote)),
      "attack"   -> blackboard.wantToAttack().toString,
      "goal"     -> blackboard.attackDestination().map(place).getOrElse("null"),
      "pressing" -> blackboard.pressOn().toString,
      "escorts"  -> list(blackboard.escorts().map(escortItem)),
      "airlift"  -> blackboard.airlift().map(airliftItem).getOrElse("null"),
      // Units with an enemy near: who chose to fight, who chose to back away, and the commonest reasons
      "fight" -> ids(near.filter(_.agent.shouldFight)),
      "flee"  -> ids(near.filterNot(_.agent.shouldFight)),
      "why"   -> list(
        near.groupBy(_.agent.fightReason).toVector
          .sortBy(-_._2.size)
          .take(4)
          .map { case (reason, units) => s"[${quote(reason)},${units.size}]" }
      ),
      // Everybody who fights
      "troops"  -> list(troops.filter(unit => unit.canAttack || unit.energyMax > 0).map(troopItem)),
      "enemies" -> list(With.units.enemy.filter(unit => unit.visible && unit.canAttack).map(enemyItem)),
      "squads"  -> list(
        With.squads.all
          .filter(_.units.nonEmpty)
          .map(squad => s"[${quote(squad.toString)},${squad.units.size}]")
      ),
      "next" -> list(
        With.macroSim.queue.take(6).map { case (request, frames) => s"[${item(request)},$frames]" }
      ),
      "cannot" -> list(
        With.macroSim.denied.take(6).map { case (request, why) =>
          s"[${item(request)},${quote(why.toString)}]"
        }
      )
    )
    fields.map { case (name, value) => quote(name) + ":" + value }.mkString("{", ",", "}")
  }

  private def escortItem(escort: Escort): String = {
    val target = escort.target.map(_.id.toString).getOrElse("null")
    s"""{"units":${ids(escort.units)},"to":${place(escort.to)},"going":${escort.going},"target":$target}"""
  }

  private def airliftItem(airlift: Airlift): String = {
    val route = list(airlift.route.map(place))
    s"""{"units":${ids(airlift.passengers)},"decoys":${airlift.decoys},"route":$route}"""
  }

  private def healthPercent(unit: UnitInfo): Int =
    100 * unit.totalHealth / Math.max(1, unit.unitClass.maxTotalHealth)

  /** Id, kind, tile, health in percent, energy, the last thing it chose to do, and the order it is on. */
  private def troopItem(unit: FriendlyUnitInfo): String = {
    val action = quote(unit.agent.lastAction.map(_.toString).getOrElse(""))
    val order  = quote(unit.bwapiUnit.getOrder.toString)
    s"[${unit.id},${unit.unitClass.id},${unit.tile.x},${unit.tile.y},${healthPercent(unit)}," +
      s"${unit.energy},$action,$order]"
  }

  /** Kind, tile and health in percent. */
  private def enemyItem(unit: UnitInfo): String =
    s"[${unit.unitClass.id},${unit.tile.x},${unit.tile.y},${healthPercent(unit)}]"
}
