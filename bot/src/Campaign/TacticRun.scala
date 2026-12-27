package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.Tile
import Micro.Actions.Action
import Micro.Agency.Commander
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Tactic.Tactics.Tactic
import bwapi.TechType
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** Run this route and fight nothing. Read from plans/<mission>.json; places are tiles.
  *
  * @param kinds BWAPI unit type names, "runners" in the plan
  * @param touch places on the route that must be stepped on exactly, such as consoles
  * @param rest  places on the route where the runners gather and wait for their shields
  */
case class Run(kinds: Set[String], route: Vector[Tile], touch: Set[Tile], rest: Set[Tile]) {
  def takes(unit: FriendlyUnitInfo): Boolean = kinds.contains(unit.unitClass.bwapiType.toString)
}

object Run {
  def read(plan: Json): Option[Run] =
    Option(plan)
      .filter(json => json.isObject && json.has("runners"))
      .map(json =>
        Run(
          json.at("runners").asJsonList.asScala.map(_.asString).toSet,
          Goal.tiles(json.at("route")),
          Goal.tiles(json.at("touch")).toSet,
          Goal.tiles(json.at("rest")).toSet
        )
      )
}

/** Carries out the blackboard run. Its units are kept out of squads by MissionPlanner.keepOut. */
class TacticRun extends Tactic {

  /** How far along the route each runner has come, and the first of them. */
  private val reached  = new mutable.HashMap[FriendlyUnitInfo, Int]
  private var furthest = 0

  private var told   = -1000
  private val health = new mutable.HashMap[FriendlyUnitInfo, Int]
  private var castAt = -1000
  private var casts  = 0

  private def runners: Vector[FriendlyUnitInfo] = With.blackboard.run()
    .map(run => With.units.ours.filter(unit => unit.complete && run.takes(unit)).toVector)
    .getOrElse(Vector.empty)

  private def fake(unit: FriendlyUnitInfo): Boolean = unit.bwapiUnit.isHallucination

  /** A hero who stays behind can still send false runners along, to be shot at. */
  private def conjurer: Option[FriendlyUnitInfo] = With.units.ours.find(unit =>
    unit.complete
      && unit.energy >= 100
      && unit.unitClass.isHero
      && unit.bwapiUnit.getType.abilities.contains(TechType.Hallucination)
  )

  override def units: Seq[FriendlyUnitInfo] = runners ++ conjurer.filterNot(runners.contains)

  override def launch(): Unit = With.blackboard.run().foreach(run => {
    val all       = runners
    val real      = all.filterNot(fake)
    val conjuring = (
      casts < 8
        && With.frame < 24 * 25
        && conjurer.exists(caster => real.exists(_.pixelDistanceCenter(caster) < 32 * 12))
    )
    if (conjuring) conjurer.foreach(caster => {
      // The runner with the fewest false ones around it
      val next = real.minBy(runner =>
        (all.count(other => fake(other) && other.pixelDistanceCenter(runner) < 64), runner.id)
      )
      caster.intend(this).setAction(new Conjure(next))
    })
    if (With.framesSince(told) > 120) {
      told = With.frame
      logRunners(real, falseOnes = all.size - real.size)
    }
    real.foreach(logHurt)
    all.foreach(advance(_, run, real, conjuring))
  })

  /** Sends one runner to its next place on the route. */
  private def advance(
      unit: FriendlyUnitInfo,
      run: Run,
      real: Vector[FriendlyUnitInfo],
      conjuring: Boolean
  ): Unit = {
    val route = run.route

    def there(i: Int): Boolean = {
      val exactly = run.touch.contains(route(i)) || i == route.size - 1
      unit.pixelDistanceCenter(route(i).center) < (if (exactly) 24 else 72)
    }

    // Shields refill in a quiet place, and nobody is left behind
    def rested(i: Int): Boolean = !run.rest.contains(route(i)) || {
      // From there they go one by one, so that what lies in wait for the first misses the second
      val ahead = real.filter(runner => reached.getOrElse(runner, 0) > i)
      if (ahead.nonEmpty || furthest > i) ahead.forall(reached(_) >= i + 4)
      else real.forall(runner =>
        runner.shieldPoints >= runner.unitClass.maxShields * 0.95
          && runner.pixelDistanceCenter(route(i).center) < 32 * 5
      )
    }

    var next =
      reached.getOrElse(unit, route.indices.minBy(i => unit.pixelDistanceCenter(route(i).center)))
    // A console pressed by one is pressed for all
    while (
      next < route.size - 1
      && ((there(next) && rested(next)) || (run.touch.contains(route(next)) && furthest > next))
    ) next += 1

    if (
      !fake(unit)
      && next > reached.getOrElse(unit, -1)
      && (run.touch.contains(route(next)) || run.rest.contains(route(next)))
    ) With.logger.debug(
      f"CAMPAIGN runner ${unit.unitClass} ${unit.id} makes for ${route(next)}, " +
        f"health ${unit.hitPoints}+${unit.shieldPoints}"
    )
    reached(unit) = next
    if (!fake(unit)) furthest = Math.max(furthest, next)
    unit.intend(this).setTerminus(route(next).center).setAction(new Sprint(route(next), conjuring))
  }

  private def logRunners(real: Vector[FriendlyUnitInfo], falseOnes: Int): Unit = {
    val who = real.map(runner =>
      f"${runner.id} at ${runner.tile} ${runner.order} health ${runner.hitPoints}+${runner.shieldPoints}"
    )
    val foes = real.headOption
      .map(runner =>
        With.units.enemy
          .filter(enemy => enemy.visible && enemy.pixelDistanceCenter(runner) < 32 * 9)
          .groupBy(_.unitClass.toString)
          .map { case (name, enemies) => name + " " + enemies.size }
          .mkString(", ")
      )
      .getOrElse("")
    With.logger.debug(
      "CAMPAIGN runners " + who.mkString("; ") + f" and $falseOnes false, foes near " + foes
    )
  }

  /** When a runner has lost health: who may have done it. */
  private def logHurt(runner: FriendlyUnitInfo): Unit = {
    val now = runner.hitPoints + runner.shieldPoints
    if (health.get(runner).exists(_ - now >= 30)) {
      val foes = With.units.all
        .filter(unit => unit.isEnemy && unit.visible && unit.pixelDistanceCenter(runner) < 32 * 7)
        .map(unit => f"${unit.unitClass} ${unit.tile} ${unit.order}")
        .take(8)
      val bullets = With.game.getBullets.toArray(Array.empty[bwapi.Bullet]).map(_.getType).distinct
      With.logger.debug(
        f"CAMPAIGN runner ${runner.id} hurt at ${runner.tile}: ${health(runner)} to $now by " +
          foes.mkString(", ") + " bullets " + bullets.mkString(", ")
      )
    }
    health(runner) = now
  }

  private class Sprint(to: Tile, stay: Boolean) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (!stay) {
        unit.agent.decision.set(to.center)
        Commander.move(unit)
      }
  }

  /** The hero makes false copies of a runner. */
  private class Conjure(runner: FriendlyUnitInfo) extends Action {
    override protected def perform(caster: FriendlyUnitInfo): Unit = if (With.framesSince(castAt) > 48) {
      castAt = With.frame
      casts += 1
      val accepted = caster.bwapiUnit.useTech(TechType.Hallucination, runner.bwapiUnit)
      With.logger.debug(
        f"CAMPAIGN hallucination of ${runner.unitClass}: accepted $accepted, energy ${caster.energy}"
      )
    }
  }
}
