package Campaign

import Lifecycle.With
import ProxyBwapi.Races.Protoss
import ProxyBwapi.Techs.Techs
import ProxyBwapi.UnitClasses.{UnitClass, UnitClasses}
import ProxyBwapi.Upgrades.{Upgrade, Upgrades}
import bwapi.{TechType, UnitType, UpgradeType}
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** What to make, from "production" in plans/<mission>.json. It replaces the usual Gateway army and its expansions.
  *
  *   steps  [[count, type],...] in order of importance: have this many. Photon Cannons go to the main base, or with a
  *          third item "each" to every base of ours. Buildings without power are not counted. An upgrade type may
  *          stand for a unit type: the count is then its level. So may a tech.
  *          [0, "others"] among the steps: all that follows waits while the money is wanted for "others" or for a
  *          standing order's building.
  *   army   [type,...] made without end from what is left, the first the most wanted. [type, most] instead of a type
  *          limits it.
  *   expand true: new bases are founded by the usual rules (MissionPlanner.expand) as well.
  *   probes at most this many workers of our own race.
  *   others [[count, type],...] made in order by units of another race that we were given: units, add-ons, missiles,
  *          and techs by their name (count 1). The army waits while one of them is possible but too dear.
  *   scvs   a Command Center we were given makes SCVs up to this many, once the first step is under way.
  */
class Production(json: Json) {
  private def kind(name: String): UnitClass = UnitClasses.get(UnitType.valueOf(name))

  private def techNamed(name: String): Option[TechType] = TechType.values.find(_.toString == name)

  /** (count, upgrade or unit). A tech and "others" have a Probe in their place here: see techs, and request(). */
  private val steps: Vector[(Int, Either[Upgrade, UnitClass])] = Option(json.at("steps"))
    .map(_.asJsonList.asScala
      .map(step => {
        val count  = step.at(0).asInteger.intValue
        val name   = step.at(1).asString
        val made   = UpgradeType.values.find(_.toString == name).map(upgrade => Left(Upgrades.get(upgrade)))
        val noUnit = count == 0 || techNamed(name).isDefined
        (count, made.getOrElse(Right(kind(if (noUnit) "Protoss_Probe" else name))))
      })
      .toVector)
    .getOrElse(Vector.empty)

  /** (unit, most), the most wanted first. */
  private val army: Vector[(UnitClass, Int)] = Option(json.at("army"))
    .map(_.asJsonList.asScala
      .map(item =>
        if (item.isArray) (kind(item.at(0).asString), item.at(1).asInteger.intValue)
        else (kind(item.asString), 400)
      )
      .toVector)
    .getOrElse(Vector.empty)

  private val scvs: Int = number("scvs").getOrElse(0)

  /** At most this many workers of our own race, from "probes". */
  val probes: Option[Int] = number("probes")

  /** New bases are founded by the usual rules, from "expand". */
  val expand: Boolean = json.has("expand")

  /** Gateways: two and so many for each base with minerals, unless rich, from "gatesPerBase". Only with "expand". */
  private val gatesPerBase: Int = number("gatesPerBase").getOrElse(5)

  /** Above this much gas, with few minerals, nobody mines gas, from "gasMost". Only with "expand". */
  private val gasMost: Int = number("gasMost").getOrElse(500)

  /** (count, name of a unit or tech) for units of another race. Without what the limits forbid: the army would wait for
    * it for ever.
    */
  private val others: Vector[(Int, String)] = Option(json.at("others"))
    .map(_.asJsonList.asScala
      .map(item => (item.at(0).asInteger.intValue, item.at(1).asString))
      .filter { case (_, name) =>
        UnitType.values.find(_.toString == name).forall(Campaign.limits.build.allows)
      }
      .toVector)
    .getOrElse(Vector.empty)

  /** The steps that are techs, by their place in the list. */
  private val techs: Vector[(Int, TechType)] = Option(json.at("steps"))
    .map(_.asJsonList.asScala.zipWithIndex
      .flatMap { case (step, index) => techNamed(step.at(1).asString).map((index, _)) }
      .toVector)
    .getOrElse(Vector.empty)

  /** The steps with a third item "each", by their place in the list. */
  private val each: Set[Int] = Option(json.at("steps"))
    .map(_.asJsonList.asScala.zipWithIndex.filter(_._1.asJsonList.size > 2).map(_._2).toSet)
    .getOrElse(Set.empty)

  private var missilesMade = 0
  private var asked        = -1000
  private var trained      = -1000
  private var filled       = -1000
  private var told         = -10000

  private def number(key: String): Option[Int] = Option(json.at(key)).map(_.asInteger.intValue)

  /** Its maker is there and idle, with all it requires. */
  private def possible(what: String): Boolean = {
    def idle(maker: UnitType) = With.units.ours.exists(unit =>
      unit.complete
        && unit.unitClass.bwapiType == maker
        && !unit.bwapiUnit.isTraining
        && !unit.bwapiUnit.isResearching
    )
    techNamed(what) match {
      case Some(tech) => idle(tech.whatResearches)
      case None       =>
        val made = UnitType.valueOf(what)
        idle(made.whatBuilds.getKey) &&
        made.requiredUnits.keySet.toArray(Array.empty[UnitType]).forall(required =>
          With.units.ours.exists(unit => unit.complete && unit.unitClass.bwapiType == required)
        )
    }
  }

  /** What a plan's army becomes where the limits forbid all of it. */
  private def standIn: Option[UnitClass] =
    Seq(Protoss.Dragoon, Protoss.Zealot).find(Campaign.canMake(_))

  private def allowed: Vector[(UnitClass, Int)] = {
    val may = army.filter { case (unit, _) => Campaign.canMake(unit) }
    if (may.isEmpty && army.nonEmpty) standIn.map(unit => (unit, 400)).toVector else may
  }

  /** The usual queue can leave makers idle for minutes with thousands in the bank. When rich, order the units
    * ourselves.
    */
  private def useIdle(): Unit = if (With.framesSince(filled) > 24 && With.self.minerals > 600) {
    filled = With.frame
    val wanted = steps.collect {
      case (count, Right(unit))
          if count > 0 && !unit.isBuilding && !unit.isWorker && Campaign.canMake(unit) => (unit, count)
    } ++ allowed
    val idle = With.units.ours
      .filter(maker =>
        maker.complete
          && maker.powered
          && wanted.exists(_._1.whatBuilds._1 == maker.unitClass)
          && !maker.bwapiUnit.isTraining
      )
      .toVector

    // Keep 300 minerals for whatever comes up
    var minerals = With.self.minerals - 300
    var gas      = With.self.gas
    var supply   = With.self.supplyTotal400 - With.self.supplyUsed400
    var ordered  = 0
    val counts   = new mutable.HashMap[UnitClass, Int]

    def countWithTrained(unit: UnitClass): Int =
      With.units.ours.count(_.unitClass == unit) +
        With.units.ours.count(maker =>
          maker.bwapiUnit.isTraining && maker.bwapiUnit.getTrainingQueue.contains(unit.bwapiType)
        )

    idle.foreach(maker =>
      wanted
        .find { case (unit, most) =>
          unit.whatBuilds._1 == maker.unitClass &&
          unit.mineralPrice <= minerals &&
          unit.gasPrice <= gas &&
          unit.supplyRequired400 <= supply &&
          counts.getOrElseUpdate(unit, countWithTrained(unit)) < most
        }
        .foreach { case (unit, _) =>
          if (maker.bwapiUnit.train(unit.bwapiType)) {
            minerals -= unit.mineralPrice
            gas -= unit.gasPrice
            supply -= unit.supplyRequired400
            counts(unit) += 1
            ordered += 1
          }
        }
    )
    if (ordered > 0 && With.framesSince(told) > 24 * 20) {
      told = With.frame
      With.logger.debug(
        f"CAMPAIGN ${idle.size} makers idle, ordered $ordered; queue of ${With.macroSim.queue.size}"
      )
    }
  }

  /** The first of "others" of which there are not enough yet. */
  private def nextOther: Option[(Int, String)] = others.find { case (count, what) =>
    techNamed(what) match {
      case Some(tech) => !With.game.self.hasResearched(tech)
      case None       =>
        val made = UnitType.valueOf(what)
        if (made == UnitType.Terran_Nuclear_Missile) missilesMade < count
        else With.units.ours.count(_.unitClass.bwapiType == made) < count
    }
  }

  /** (minerals, gas) */
  private def priceOf(what: String): (Int, Int) =
    techNamed(what)
      .map(tech => (tech.mineralPrice, tech.gasPrice))
      .getOrElse({
        val made = UnitType.valueOf(what)
        (made.mineralPrice, made.gasPrice)
      })

  /** Asks the game plan for everything, once a frame. */
  def request(plan: CampaignGameplan): Unit = {
    // Workers go back to the minerals while gas lies unused
    if (expand && With.self.minerals < 300) plan.gasLimitCeiling(gasMost)
    // An army that needs no gas, such as Zealots only, leaves it to the upgrades
    if (expand && Campaign.limits.any && allowed.nonEmpty && allowed.forall(_._1.gasPrice == 0))
      plan.gasLimitCeiling(250)

    val next   = nextOther
    val prices =
      next.map { case (_, what) => priceOf(what) }.filter(_ => next.exists(o => possible(o._2))).toSeq ++
        StandingOrder.wanted.map(building => (building.mineralPrice, building.gasPrice))
    val saving = prices.exists { case (minerals, gas) =>
      With.self.minerals < minerals || With.self.gas < gas
    }

    requestSteps(plan, saving)
    next.foreach { case (_, what) => makeOther(what) }
    if (!saving) allowed.foreach { case (unit, most) =>
      plan.pump(unit, if (unit == Protoss.HighTemplar && Economy.spareGas) most + 8 else most)
    }
    if (!saving) useIdle()
    if (!next.exists(_._2 == "Terran_Nuclear_Silo")) trainScvs()
  }

  /** @param saving whether to ask for nothing after the step [0, "others"] */
  private def requestSteps(plan: CampaignGameplan, saving: Boolean): Unit = {
    // Without gas a step of Dragoons would hold up everything behind it: Zealots will do
    val noGas = (
      expand
        && With.self.gas < 50
        && !With.units.ours.exists(unit => Protoss.Assimilator(unit) && unit.complete)
        && Campaign.canMake(Protoss.Zealot)
    )

    def cannons(count: Int, everywhere: Boolean): Unit =
      if (everywhere) With.geography.ourBases
        .filter(_.townHall.exists(hall =>
          Protoss.Nexus(hall)
            && hall.complete
            && With.units.ours.count(cannon =>
              Protoss.PhotonCannon(cannon) && cannon.pixelDistanceCenter(hall) < 32 * 15
            ) < count
        ))
        .foreach(plan.buildDefensesAtBase(count, Protoss.PhotonCannon, Seq.empty, _))
      else plan.buildCannonsAtMain(count)

    val now = if (saving && steps.exists(_._1 == 0)) steps.takeWhile(_._1 > 0) else steps
    now.zipWithIndex.filter(_._1._1 > 0).foreach {
      case (_, index) if techs.exists(_._1 == index) =>
        plan.get(Techs.get(techs.find(_._1 == index).get._2))
      case ((level, Left(upgrade)), _)   => plan.get(upgrade, level)
      case ((count, Right(unit)), index) =>
        if (unit == Protoss.PhotonCannon) cannons(count, everywhere = each(index))
        else if (unit == Protoss.Assimilator) plan.pumpGasPumps(count)
        // More Gateways than the bases can feed only take money from the army
        else if (unit == Protoss.Gateway && expand && With.self.minerals < 800)
          plan.getWorking(Math.min(count, 2 + gatesPerBase * Math.max(1, plan.miningBases)), unit)
        else if (unit.isBuilding) plan.getWorking(count, unit)
        else if (noGas && unit == Protoss.Dragoon) plan.get(Math.min(count, 8), Protoss.Zealot)
        else if (!unit.isWorker && !Campaign.canMake(unit))
          standIn.filter(_ => Campaign.limits.any).foreach(plan.get(count, _))
        else plan.get(count, unit)
    }
  }

  /** PurpleWave plans for its own race only, so units of another race get their orders here, once a second. */
  private def makeOther(what: String): Unit = if (With.framesSince(asked) > 24) {
    asked = With.frame

    def free(maker: UnitType) = With.units.ours
      .filter(unit => unit.complete && unit.unitClass.bwapiType == maker)
      .map(_.bwapiUnit)
      .filter(unit => !unit.isTraining && !unit.isResearching && !unit.isConstructing)

    techNamed(what) match {
      case Some(tech) => free(tech.whatResearches).foreach(_.research(tech))
      case None       =>
        val made    = UnitType.valueOf(what)
        val started = free(made.whatBuilds.getKey)
          .filter(maker => !made.isAddon || maker.getAddon == null)
          .exists(maker => if (made.isAddon) maker.buildAddon(made) else maker.train(made))
        if (started) {
          if (made == UnitType.Terran_Nuclear_Missile) missilesMade += 1
          With.logger.debug(f"CAMPAIGN making $what")
        }
    }
  }

  private def trainScvs(): Unit = {
    val firstStepBegun = steps.headOption.forall { case (_, made) =>
      With.units.ours.exists(unit => made.fold(_ => true, _(unit)))
    }
    if (
      firstStepBegun
      && With.framesSince(trained) > 24
      && With.self.minerals >= 50
      && With.units.ours.count(_.unitClass.bwapiType == UnitType.Terran_SCV) < scvs
    )
      With.units.ours
        .find(unit =>
          unit.complete
            && unit.unitClass.bwapiType == UnitType.Terran_Command_Center
            && !unit.bwapiUnit.isTraining
        )
        .foreach(hall => {
          trained = With.frame
          hall.bwapiUnit.train(UnitType.Terran_SCV)
        })
  }
}

object Production {
  def read(plan: Option[Json]): Option[Production] =
    plan.flatMap(options => Option(options.at("production"))).map(new Production(_))
}
