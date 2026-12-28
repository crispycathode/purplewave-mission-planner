package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.Tile
import Micro.Actions.Action
import Micro.Agency.Commander
import ProxyBwapi.Races.{Protoss, Terran}
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Tactics.Tactic
import bwapi.TechType
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** "matrix": {"first", "party", "at", "fly"}. The runner stays and kills at "first", which brings the enemy's Science
  * Vessels to look for him. Our Dark Archons wait at "party" and take the first that comes. It flies by "fly" to the
  * resting place "at", and he goes on from there under its Defensive Matrix. Without Dark Archons, or after "until"
  * frames, he goes on alone.
  */
case class Matrix(first: Tile, party: Tile, at: Tile, fly: Vector[Tile], until: Int)

/** Run this route and fight nothing. Read from plans/<mission>.json; places are tiles.
  *
  * @param kinds BWAPI unit type names, "runners" in the plan
  * @param touch places on the route that must be stepped on exactly, such as consoles
  * @param rest  places on the route where the runners gather and wait for their shields. Who can cloak refills his
  *              energy at such a place, in the open
  * @param hold  a place where they wait for the others to clear the way
  * @param fight places, also in the route, where he kills what stands about, traps first: a crowd in a corridor stops
  *              even one they cannot see
  * @param after "after": [[[x,y], [x,y]...]...] in the plan: at the first place of each list they wait until the
  *              enemy's buildings that the mission put on the others are gone
  * @param band  who clears the way for a Terran runner, straight on
  * @param front the place the band goes to now
  */
case class Run(
    kinds: Set[String],
    route: Vector[Tile],
    touch: Set[Tile],
    rest: Set[Tile],
    hold: Option[Tile] = None,
    fight: Set[Tile] = Set.empty,
    after: Map[Tile, Vector[Tile]] = Map.empty,
    matrix: Option[Matrix] = None,
    band: Set[FriendlyUnitInfo] = Set.empty,
    front: Option[Tile] = None
) {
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
          Goal.tiles(json.at("rest")).toSet,
          fight = Goal.tiles(json.at("fight")).toSet,
          after = Option(json.at("after"))
            .map(_.asJsonList.asScala.map(list => {
              val tiles = Goal.tiles(list)
              (tiles.head, tiles.tail)
            }).toMap)
            .getOrElse(Map.empty),
          matrix = Option(json.at("matrix")).map(matrix)
        )
      )

  private def matrix(json: Json): Matrix = {
    def tile(key: String) = Tile(json.at(key).at(0).asInteger, json.at(key).at(1).asInteger)
    Matrix(
      tile("first"),
      tile("party"),
      tile("at"),
      Goal.tiles(json.at("fly")),
      Option(json.at("until")).map(_.asInteger.intValue).getOrElse(12000)
    )
  }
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
  private var hidAt  = -1000

  /** The energy with which a runner who cloaks goes on from a resting place. */
  private val enough = 230

  private def hides(unit: FriendlyUnitInfo): Boolean =
    unit.bwapiUnit.getType.abilities.contains(TechType.Personnel_Cloaking)

  /** Waits at a resting place for his energy and health, unless somebody found him there. */
  private def refills(unit: FriendlyUnitInfo, run: Run, i: Int): Boolean = hides(unit) &&
    run.rest.contains(run.route(i)) &&
    (unit.energy < enough ||
      unit.hitPoints < unit.unitClass.maxHitPoints * (if (With.self.isTerran) 0.9 else 0.95) &&
      (!With.self.isTerran || With.units.ours.exists(medic =>
        Terran.Medic(medic) && medic.complete && medic.energy >= 10 &&
          medic.pixelDistanceCenter(unit) < 32 * 12
      )) /* nobody else heals him */ ) &&
    victim(unit, run, i).isEmpty && unit.pixelDistanceCenter(run.route(i).center) < 96

  /** Whom the game would not let a runner attack, and when. */
  private val refused = new mutable.HashMap[UnitInfo, Int]

  /** What to kill at the next place. Who is badly hurt in such a fight goes back to the last resting place first, and
    * comes again.
    */
  private def victim(unit: FriendlyUnitInfo, run: Run, i: Int): Option[UnitInfo] =
    if (!run.fight.contains(run.route(i)) || unit.pixelDistanceCenter(run.route(i).center) > 32 * 8) None
    else
      Maff.minBy(With.units.enemy.filter(e =>
        e.visible && e.alive && !e.flying && !e.invincible &&
          !refused.get(e).exists(With.framesSince(_) < 48) && e.canAttackGround &&
          // 25 damage a shot, and they see him
          !(With.self.isTerran && e.unitClass.toString.contains("Trap")) &&
          e.pixelDistanceCenter(run.route(i).center) < 32 * 7
      ))(e => unit.pixelDistanceEdge(e) + (if (e.unitClass.toString.contains("Trap")) 0 else 320))

  /** At home, where he waits for the army, raiders come by: he hides from them there as well. */
  private def hunted(unit: FriendlyUnitInfo, run: Run, i: Int): Boolean = run.after.contains(run.route(i)) &&
    With.units.enemy.exists(e =>
      e.visible && !e.unitClass.isBuilding && e.canAttackGround && e.pixelDistanceCenter(unit) < 32 * 20
    )

  private val stoodAt = new mutable.HashMap[FriendlyUnitInfo, (Tile, Int)]

  /** Who has not left his place for two seconds and does not rest is shut in, by whoever stands next to him. */
  private def jailer(unit: FriendlyUnitInfo, waits: Boolean): Option[UnitInfo] = {
    if (waits || stoodAt.get(unit).forall(_._1.tileDistanceFast(unit.tile) >= 2))
      stoodAt(unit) = (unit.tile, With.frame)
    if (With.framesSince(stoodAt(unit)._2) < 48) None
    else
      Maff.minBy(With.units.all.filter(e =>
        e.visible && e.alive && !e.isOurs && !e.flying && !e.invincible && unit.pixelDistanceEdge(e) < 64
      ))(unit.pixelDistanceEdge(_))
  }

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

  /** While a worker carries something past those it should win over, the others keep still: they would kill the Drones
    * we are about to get, or go to found a base on the other side of the map.
    */
  private def still: Vector[FriendlyUnitInfo] = if (runners.isEmpty || !runners.forall(_.unitClass.isWorker))
    Vector.empty
  else
    With.units.ours.filter(u =>
      u.complete && !u.unitClass.isBuilding && u.unitClass.canMove && !runners.contains(u)
    ).toVector

  private object Still extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (unit.bwapiUnit.getOrder != bwapi.Order.HoldPosition && With.frame % 4 == 0)
        unit.bwapiUnit.holdPosition()
  }

  /** Who waits at home for the army is a prey for a cloaked enemy, such as a Dark Templar, which nobody shoots at
    * unless an Overlord sees it.
    */
  private var watcher: Option[FriendlyUnitInfo] = None

  private def watch(run: Run): Unit = {
    val waits = runners.find(u =>
      reached.get(u).exists(i => run.after.get(run.route(i)).exists(_.exists(Economy.stands)))
    )
    watcher = if (waits.isEmpty || !With.self.isZerg) None
    else
      watcher.filter(_.alive).orElse(Maff.minBy(With.units.ours.filter(o =>
        ProxyBwapi.Races.Zerg.Overlord(o) && o.complete
      ))(_.pixelDistanceCenter(waits.get)))
    for (w <- watcher; u <- waits) w.intend(this).setCanFlee(false).setAction(new Hover(u))
  }

  private class Hover(over: FriendlyUnitInfo) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (unit.pixelDistanceCenter(over) > 48 && With.frame % 12 == 0) unit.bwapiUnit.move(over.pixel.bwapi)
  }

  /** Our own army can stand on a beacon so close together that the runner finds no way in. Whoever of ours stands on
    * such a place while a runner is close goes some way off.
    */
  private def crowd: Vector[FriendlyUnitInfo] = With.blackboard.run()
    .map(run =>
      runners.filterNot(fake)
        .flatMap(runner =>
          reached.get(runner).map(run.route(_)).filter(place =>
            run.touch.contains(place) && runner.pixelDistanceCenter(place.center) < 32 * 16
          )
        )
        .headOption
        .toVector
        .flatMap(place =>
          With.units.ours.filter(unit =>
            unit.complete && !unit.flying && !unit.unitClass.isBuilding && !unit.unitClass.isWorker &&
              unit.unitClass.canMove && !run.takes(unit) && unit.pixelDistanceCenter(place.center) < 32 * 11
          )
        )
    )
    .getOrElse(Vector.empty)

  private class Aside extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (With.framesSince(acted.getOrElse(unit, -1000)) >= 24) {
        acted(unit) = With.frame
        // Towards the middle of our own bases, where the way is open, for straight away from it may be a cliff
        unit.agent.decision.set(With.geography.home.center)
        Commander.move(unit)
      }
  }

  /** Who clears the way for a Terran runner: straight on, shooting at whatever comes in sight. A Medic stays with him
    * and heals him, or goes with the others if there is none.
    */
  private def band: Vector[FriendlyUnitInfo] =
    With.blackboard.run().map(_.band.filter(_.alive).toVector).getOrElse(Vector.empty)

  private val stung = new mutable.HashMap[FriendlyUnitInfo, Int]
  private class Onward(to: Tile) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit = {
      val body = unit.bwapiUnit
      if (
        Terran.Marine(unit) && unit.hitPoints >= 25 && !body.isStimmed &&
        With.framesSince(stung.getOrElse(unit, -1000)) > 48 && With.self.hasTech(Terran.Stim) &&
        With.units.enemy.count(e =>
          e.visible && !e.flying && !e.invincible && !e.unitClass.isBuilding && e.canAttackGround &&
            e.pixelDistanceEdge(unit) < 32 * 6
        ) >= 3
      ) { stung(unit) = With.frame; body.useTech(TechType.Stim_Packs) }
      val hero = if (Terran.Medic(unit)) Maff.minBy(runners)(_.pixelDistanceCenter(unit)) else None
      if (
        With.framesSince(acted.getOrElse(unit, -1000)) >= (if (hero.isDefined) 24 else 72) ||
        body.isIdle && With.framesSince(acted.getOrElse(unit, -1000)) >= 12
      ) {
        if (
          hero.exists(h =>
            h.hitPoints < h.unitClass.maxHitPoints && unit.energy >= 2 &&
              h.pixelDistanceCenter(unit) < 32 * 10
          )
        ) {
          acted(unit) = With.frame
          if (body.getOrder != bwapi.Order.MedicHeal) body.useTech(TechType.Healing, hero.get.bwapiUnit)
        } else if (hero.exists(_.pixelDistanceCenter(unit) > 96)) {
          acted(unit) = With.frame
          body.move(hero.get.pixel.bwapi)
        } else if (
          hero.isEmpty && !body.isAttackFrame &&
          !(body.getOrder == bwapi.Order.AttackUnit && body.getOrderTarget != null &&
            body.getOrderTarget.exists && body.isInWeaponRange(body.getOrderTarget)) &&
          (unit.pixelDistanceCenter(to.center) > 96 || body.isIdle)
        ) { acted(unit) = With.frame; body.attack(to.center.bwapi) }
      }
    }
  }

  override def units: Seq[FriendlyUnitInfo] = band ++ watcher.toSeq ++ crowd ++ still ++ runners ++
    conjurer.filterNot(runners.contains) ++ thieves ++ vessels

  private def helped: Boolean = With.blackboard.run().exists(_.matrix.isDefined)

  private def thieves: Vector[FriendlyUnitInfo] =
    if (helped) With.units.ours.filter(u => Protoss.DarkArchon(u) && u.complete).toVector else Vector.empty

  private def vessels: Vector[FriendlyUnitInfo] =
    if (helped) With.units.ours.filter(u => Terran.ScienceVessel(u) && u.complete).toVector else Vector.empty

  private var flown = 0
  private val acted = new mutable.HashMap[FriendlyUnitInfo, Int]

  private class Act(act: FriendlyUnitInfo => Unit) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (With.framesSince(acted.getOrElse(unit, -1000)) >= 12) {
        acted(unit) = With.frame
        act(unit)
      }
  }

  private def help(matrix: Matrix): Unit = {
    val prey = if (vessels.nonEmpty) Vector.empty
    else
      With.units.enemy.filter(e =>
        Terran.ScienceVessel(e) && e.visible && thieves.exists(_.pixelDistanceCenter(e) < 32 * 24)
      ).toVector
    val near = Maff.minBy(for (t <- thieves if t.energy >= 150; e <- prey) yield (t, e))(pair =>
      pair._1.pixelDistanceCenter(pair._2)
    )
    thieves.foreach(t =>
      t.intend(this).setCanFight(false).setCanFlee(false).setAction(new Act(u =>
        if (near.exists(_._1 == u)) {
          With.logger.debug(
            f"CAMPAIGN thief at ${u.tile} energy ${u.energy} goes for a Science Vessel at ${near.get._2.tile}"
          )
          u.bwapiUnit.useTech(TechType.Mind_Control, near.get._2.bwapiUnit)
        } else if (u.pixelDistanceCenter(matrix.party.center) > 96)
          u.bwapiUnit.move(matrix.party.center.bwapi)
      ))
    )
    val hero = runners.find(!fake(_))
    vessels.foreach(v =>
      v.intend(this).setCanFight(false).setCanFlee(false).setAction(new Act(u => {
        // The Science Vessel is seen, and would be shot down if it waited beside him
        val ready = hero.filter(h =>
          h.pixelDistanceCenter(matrix.at.center) < 96 &&
            (flown > 0 || h.shieldPoints >= h.unitClass.maxShields * 0.9)
        )
        if (With.frame % 240 < 12)
          With.logger.debug(f"CAMPAIGN our Science Vessel at ${u.tile} energy ${u.energy}")
        if (ready.isEmpty) u.bwapiUnit.move(matrix.party.center.bwapi)
        else {
          while (flown < matrix.fly.size && u.pixelDistanceCenter(matrix.fly(flown).center) < 96) flown += 1
          if (flown < matrix.fly.size) u.bwapiUnit.move(matrix.fly(flown).center.bwapi)
          else if (
            u.energy >= 100 && ready.get.matrixPoints <= 0 &&
            ready.get.shieldPoints >= ready.get.unitClass.maxShields * 0.97
          ) {
            With.logger.debug(
              s"CAMPAIGN Defensive Matrix: ${u.bwapiUnit.useTech(TechType.Defensive_Matrix, ready.get.bwapiUnit)}"
            )
          }
        }
      }))
    )
  }

  /** Whether the runner has to wait at this place for the Science Vessel. */
  private def awaits(unit: FriendlyUnitInfo, at: Tile): Boolean =
    With.blackboard.run().flatMap(_.matrix).exists(m =>
      at == m.first && vessels.isEmpty && thieves.nonEmpty && With.frame < m.until ||
        at == m.at && vessels.exists(v => v.energy >= 95) && unit.matrixPoints <= 0
    )

  override def launch(): Unit = With.blackboard.run().foreach(run => {
    val all = runners
    watch(run)
    run.matrix.foreach(help)
    run.front.foreach(place =>
      band.foreach(_.intend(this).setCanFight(false).setCanFlee(false).setAction(new Onward(place)))
    )
    crowd.foreach(_.intend(this).setCanFight(false).setCanFlee(false).setAction(new Aside))
    still.foreach(_.intend(this).setCanFight(false).setCanFlee(false).setAction(Still))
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
      logRunners(run, real, falseOnes = all.size - real.size)
    }
    real.foreach(logHurt)
    all.foreach(advance(_, run, real, conjuring))
  })

  private class Pace(at: Tile) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = if (With.framesSince(paced) >= 6) {
      paced = With.frame
      u.bwapiUnit.move(at.center.add(if (With.frame / 24 % 2 == 0) 20 else -20, 0).bwapi)
    }
  }

  private var paced = -1000

  /** Sends one runner to its next place on the route. */
  private def advance(
      unit: FriendlyUnitInfo,
      run: Run,
      real: Vector[FriendlyUnitInfo],
      conjuring: Boolean
  ): Unit = {
    val route = run.route

    def there(i: Int): Boolean =
      if (i < route.size - 1 && Jumps.waits(route(i).center, route(i + 1).center))
        Jumps.passed(unit.pixel, route(i).center, route(i + 1).center)
      else {
        val exactly = run.touch.contains(route(i)) || i == route.size - 1
        unit.pixelDistanceCenter(route(i).center) < (if (exactly) 24 else 72)
      }

    // Shields refill in a quiet place, and nobody is left behind
    def rested(i: Int): Boolean = unit.matrixPoints > 0 &&
      run.matrix.exists(m => !m.at.equals(route(i))) /* it does not last a minute */ ||
      !awaits(unit, route(i)) &&
      !run.hold.contains(route(i)) && !run.after.get(route(i)).exists(_.exists(Economy.stands)) &&
      !refills(unit, run, i) && victim(unit, run, i).isEmpty &&
      (!run.rest.contains(route(i)) || {
        // From there they go one by one, so that what lies in wait for the first misses the second
        val ahead = real.filter(runner => reached.getOrElse(runner, 0) > i)
        if (ahead.nonEmpty || furthest > i) ahead.forall(reached(_) >= i + 4)
        else real.forall(runner =>
          runner.shieldPoints >= runner.unitClass.maxShields * 0.95
            && runner.pixelDistanceCenter(route(i).center) < 32 * 5
        )
      })

    var next =
      reached.getOrElse(
        unit,
        if (run.after.contains(route.head)) 0
        else route.indices.minBy(i => unit.pixelDistanceCenter(route(i).center))
      )
    // A console pressed by one is pressed for all
    while (
      next < route.size - 1
      && ((there(next) && rested(next)) || (run.touch.contains(route(next)) && furthest > next))
    ) next += 1
    if (hides(unit) && !With.self.isTerran && unit.hitPoints < 180 && victim(unit, run, next).isDefined)
      route.indices.filter(i => i < next && run.rest.contains(route(i))).lastOption.foreach(i => {
        next = i
        With.logger.debug(
          f"CAMPAIGN runner ${unit.id} goes back to rest at ${route(i)}, health ${unit.hitPoints}"
        )
      })

    if (
      !fake(unit)
      && next > reached.getOrElse(unit, -1)
      && (run.touch.contains(route(next)) || run.rest.contains(route(next)))
    ) With.logger.debug(
      f"CAMPAIGN runner ${unit.unitClass} ${unit.id} makes for ${route(next)}, " +
        f"health ${unit.hitPoints}+${unit.shieldPoints}"
    )
    // Cloaked as soon as anybody could shoot, for as long as the energy lasts
    if (refills(unit, run, next) && !hunted(unit, run, next)) {
      if (unit.cloaked && With.framesSince(hidAt) > 24) {
        hidAt = With.frame
        unit.bwapiUnit.decloak()
      }
    } else if (
      With.self.isTerran && hides(unit) && unit.cloaked && run.hold.contains(route(next)) && there(next) &&
      With.framesSince(hidAt) > 48 && !With.units.enemy.exists(enemy =>
        enemy.visible && enemy.canAttackGround && enemy.pixelDistanceCenter(unit) < 32 * 15
      )
    ) {
      // Nobody is near while he waits for the others
      hidAt = With.frame
      unit.bwapiUnit.decloak()
    } else cloakIfSeen(unit, if (run.after.contains(route(next))) 20 else 13)
    reached(unit) = next
    if (!fake(unit)) furthest = Math.max(furthest, next)
    val prey = victim(unit, run, next).orElse(
      if (hides(unit)) jailer(unit, conjuring || run.rest.contains(route(next)) && there(next)) else None
    )
    // Whoever stands idle strikes at passers-by, and the enemy answers with a Science Vessel: keep pacing
    if (
      prey.isEmpty && !fake(unit) && unit.unitClass.isHero && unit.cloaked &&
      run.rest.contains(route(next)) && unit.pixelDistanceCenter(route(next).center) < 64
    ) unit.intend(this).setCanFight(false).setCanFlee(false).setAction(new Pace(route(next)))
    else if (prey.isDefined) unit.intend(this).setCanFlee(false).setAction(new Kill(prey.get))
    else {
      // A step beside the last beacon is not on it, and he can be killed there
      val exact = Jumps.any && next == route.size - 1 || run.touch.contains(route(next))
      unit.intend(this).setTerminus(route(next).center)
        .setAction(new Sprint(route(next), conjuring, exact))
    }
  }

  private def cloakIfSeen(unit: FriendlyUnitInfo, tiles: Int): Unit = {
    def threatened = With.units.enemy.exists(enemy =>
      enemy.visible && enemy.canAttackGround && enemy.pixelDistanceCenter(unit) < 32 * tiles
    )
    if (hides(unit) && !unit.cloaked && unit.energy >= 35 && With.framesSince(hidAt) > 24 && threatened) {
      hidAt = With.frame
      With.logger.debug(
        f"CAMPAIGN runner ${unit.unitClass} cloaks at ${unit.tile}, energy ${unit.energy}: " +
          unit.bwapiUnit.cloak()
      )
    }
  }

  private def logRunners(run: Run, real: Vector[FriendlyUnitInfo], falseOnes: Int): Unit = {
    def goal(runner: FriendlyUnitInfo): String = reached.get(runner).map(n =>
      f" for ${run.route(n)}" +
        victim(runner, run, n).map(e => f" against ${e.unitClass} at ${e.tile}").getOrElse("")
    ).getOrElse("")

    def energy(runner: FriendlyUnitInfo): String =
      if (hides(runner)) f" energy ${runner.energy} ${if (runner.cloaked) "cloaked" else "in sight"}" else ""

    val who = real.map(runner =>
      f"${runner.id} at ${runner.tile} ${runner.order} health ${runner.hitPoints}+${runner.shieldPoints}" +
        goal(runner) + energy(runner)
    )
    val foes = real.headOption
      .map(runner =>
        With.units.enemy
          .filter(enemy => enemy.visible && enemy.pixelDistanceCenter(runner) < 32 * 9)
          .groupBy(_.unitClass.toString)
          .map { case (name, enemies) =>
            name + " " + enemies.size + (
              if (name.contains("Trap") || enemies.size < 6) enemies.map(_.tile).mkString(" at ", " ", "")
              else ""
            )
          }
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

  /** The last steps to a teleporter are the game's own move, for the usual one stops a tile short of it. */
  private class Sprint(to: Tile, stay: Boolean, exact: Boolean) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (!stay) {
        if (exact && unit.pixelDistanceCenter(to.center) < 32 * 5) {
          if (With.framesSince(acted.getOrElse(unit, -1000)) >= 12) {
            acted(unit) = With.frame
            unit.bwapiUnit.move(to.center.bwapi)
          }
        } else {
          unit.agent.decision.set(to.center)
          Commander.move(unit)
        }
      }
  }

  private class Kill(foe: UnitInfo) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (
        unit.bwapiUnit.getOrderTarget != foe.bwapiUnit && !unit.bwapiUnit.isAttackFrame ||
        unit.bwapiUnit.isIdle
      ) {
        if (With.frame % 24 == 0) With.logger.debug(
          f"CAMPAIGN runner attacks ${foe.unitClass} ${foe.hitPoints} at ${foe.tile} from ${unit.tile}"
        )
        if (!unit.bwapiUnit.attack(foe.bwapiUnit)) {
          refused(foe) = With.frame
          With.logger.debug(
            f"CAMPAIGN runner cannot attack ${foe.unitClass} at ${foe.tile}, order ${unit.order}, seen ${foe.visible}"
          )
        }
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
