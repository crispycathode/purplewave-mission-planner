package Campaign

import Information.Geography.Types.Base
import Lifecycle.With
import Placement.Access.{PlaceLabels, PlacementQuery}
import ProxyBwapi.Races.{Protoss, Terran, Zerg}
import ProxyBwapi.Techs.Techs
import ProxyBwapi.UnitClasses.{UnitClass, UnitClasses}
import ProxyBwapi.Upgrades.{Upgrade, Upgrades}
import bwapi.{TechType, UnitType, UpgradeType}
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** What to make, from "production" in plans/<mission>.json. It replaces the usual Gateway army and its expansions.
  *
  *   steps  [[count, type],...] in order of importance: have this many. Workers may be among them. Photon Cannons, or
  *          the colonies and Bunkers of the other races, go to the main base, or with a third item "each" to every base
  *          of ours. Buildings without power are not counted. An upgrade type may stand for a unit type: the count is
  *          then its level. So may a tech. [0, "others"] among the steps: all that follows waits while the money is
  *          wanted for "others" or for a standing order's building.
  *   army   [type,...] made without end from what is left, the first the most wanted. [type, most] instead of a type
  *          limits it.
  *   expand true: new bases are founded by the usual rules (MissionPlanner.expand) as well.
  *   probes at most this many workers of our own race.
  *   others [[count, type],...] made in order by units of another race that we were given: units, add-ons, missiles,
  *          and techs by their name (count 1). With a third number only once we have so many workers. The army waits
  *          while one of them is possible but too dear.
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

  /** The mission is to have so much money: nothing is made beyond the steps, from "hoard". */
  def hoard: Boolean = json.has("hoard") || banking

  /** So many conquests, then no more marches: the bank fills on the bases we have. From "bankAfter", with "bankArmy" as
    * the army kept meanwhile.
    */
  val bankAfter: Option[Int] = Option(json.at("bankAfter")).map(_.asInteger.intValue)
  private val bankArmy: Int  = Option(json.at("bankArmy")).map(_.asInteger.intValue).getOrElse(40)
  var banking                = false

  /** New bases are founded by the usual rules, from "expand". */
  def expand: Boolean  = json.has("expand") || short
  val oneBase: Boolean = json.has("oneBase")

  /** No more bases with minerals than this, from "basesMost". */
  val basesMost: Int = Option(json.at("basesMost")).map(_.asInteger.intValue).getOrElse(99)

  /** What the bases of a hoarder still hold will not fill the bank, and his army can take another. Not once the bank is
    * well on its way: a new base costs more than it brings in by then.
    */
  private def short: Boolean = hoard && !oneBase && With.self.minerals < 4000 &&
    With.geography.ourBases.nonEmpty &&
    With.units.ours.count(u => u.complete && u.isAny(Zerg.Hydralisk, Zerg.Mutalisk, Zerg.Lurker)) >= 14 &&
    With.self.minerals + With.geography.ourMiningBases.map(_.mineralsLeft).sum < 12000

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

  /** How many workers there must be before one of them is wanted, its third item. */
  private val othersFrom: Map[(Int, String), Int] = Option(json.at("others"))
    .map(_.asJsonList.asScala
      .filter(_.asJsonList.size > 2)
      .map(item => ((item.at(0).asInteger.intValue, item.at(1).asString), item.at(2).asInteger.intValue))
      .toMap)
    .getOrElse(Map.empty)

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
  private def standIn: Option[UnitClass] = (
    if (With.self.isZerg) Seq(Zerg.Hydralisk, Zerg.Zergling)
    else if (With.self.isTerran) Seq(Terran.Goliath, Terran.Marine)
    else Seq(Protoss.Dragoon, Protoss.Zealot)
  ).find(Campaign.canMake(_))

  /** What our race makes with minerals alone. */
  private def plain: UnitClass =
    if (With.self.isZerg) Zerg.Zergling else if (With.self.isTerran) Terran.Marine else Protoss.Zealot

  private def allowed: Vector[(UnitClass, Int)] = {
    val may = army.filter { case (unit, _) => Campaign.canMake(unit) }
    if (banking) Vector.empty
    else if (may.isEmpty && army.nonEmpty) standIn.map(unit => (unit, 400)).toVector else may
  }

  /** Zerglings cost no gas: with minerals to spare and no gas, larvae should not wait for Hydralisks that never
    * come.
    */
  private def mostOf(unit: UnitClass, most: Int): Int = {
    if (roomForFlyers && (Zerg.Zergling == unit || Zerg.Hydralisk == unit))
      return Math.min(most, if (Zerg.Hydralisk == unit) 70 else if (idleMinerals) 200 else 20)
    if (roomForFlyers && Zerg.Mutalisk == unit) return Math.max(most, 24)
    if (Terran.Marine == unit && With.self.isTerran && gasStarved) return Math.max(most, 200)
    val spare = With.self.isZerg && With.self.minerals > 1500 && With.self.gas < 200
    // Spare gas becomes Mutalisks: more fighting strength for the same minerals
    val gas = With.self.isZerg && With.self.gas > 800 && With.self.minerals < 600
    if (Zerg.Zergling == unit && spare || Zerg.Mutalisk == unit && gas) Math.max(most, 200) else most
  }

  /** One geyser does not feed Tanks and Goliaths: minerals that lie about become Marines, from more Barracks. */
  private def gasStarved: Boolean = With.self.minerals > 1200 && With.self.gas < 200

  /** Minerals lie idle with supply to spare, as the room kept for Mutalisks waits for gas. */
  private def idleMinerals: Boolean = With.self.minerals > 1200 && With.self.gas < 200 &&
    With.self.supplyUsed400 + 12 + 4 * Math.max(0, 24 - With.units.ours.count(Zerg.Mutalisk(_))) < 400

  private var roomForFlyers = false

  /** What the game requires for it stands. An order without that is refused, and the larva would try the same again
    * and again.
    */
  private def makable(unit: UnitClass): Boolean =
    !With.self.isZerg || unit.bwapiType.requiredUnits.keySet.toArray(Array.empty[UnitType]).forall(required =>
      required == UnitType.Zerg_Larva || With.units.ours.exists(ours =>
        ours.openForBusiness && (
          ours.unitClass.bwapiType == required
            || required == UnitType.Zerg_Spire && Zerg.GreaterSpire(ours)
            || required == UnitType.Zerg_Hatchery && ours.isAny(Zerg.Lair, Zerg.Hive)
            || required == UnitType.Zerg_Lair && Zerg.Hive(ours)
        )
      )
    )

  /** The usual queue can leave makers idle for minutes with thousands in the bank. When rich, order the units
    * ourselves.
    */
  private def useIdle(): Unit = if (!hoard && With.framesSince(filled) > 24 && With.self.minerals > 600) {
    filled = With.frame
    val wanted = steps.collect {
      case (count, Right(unit))
          if count > 0 && !unit.isBuilding && !unit.isWorker && Campaign.canMake(unit) => (unit, count)
    } ++ allowed.map { case (unit, most) => (unit, mostOf(unit, most)) }
    val ready = wanted.filter(w => makable(w._1))
    val idle  = With.units.ours
      .filter(maker =>
        maker.complete
          && maker.powered
          && wanted.exists(_._1.whatBuilds._1 == maker.unitClass)
          && !maker.bwapiUnit.isTraining
      )
      .toVector
      .drop(if (With.self.isZerg) 2 else 0) // Larvae for Overlords and Drones

    // Keep 300 minerals for whatever comes up
    var minerals = With.self.minerals - 300
    var gas      = With.self.gas
    var supply   = With.self.supplyTotal400 - With.self.supplyUsed400
    var ordered  = 0
    val counts   = new mutable.HashMap[UnitClass, Int]

    def countWithTrained(unit: UnitClass): Int = {
      val there = With.units.ours.count(x =>
        x.unitClass == unit || unit == Terran.SiegeTankUnsieged && x.unitClass == Terran.SiegeTankSieged
      )
      if (With.self.isZerg)
        there + unit.copiesProduced * With.units.ours.count(egg => Zerg.Egg(egg) && egg.buildType == unit)
      else
        there + With.units.ours.count(maker =>
          maker.bwapiUnit.isTraining && maker.bwapiUnit.getTrainingQueue.contains(unit.bwapiType)
        )
    }

    idle.foreach(maker =>
      ready
        .find { case (unit, most) =>
          unit.whatBuilds._1 == maker.unitClass &&
          // A Factory without a Machine Shop makes no Tanks
          (!With.self.isTerran || maker.bwapiUnit.canTrain(unit.bwapiType)) &&
          unit.mineralPrice <= minerals &&
          unit.gasPrice <= gas &&
          unit.supplyRequired400 * unit.copiesProduced <= supply &&
          counts.getOrElseUpdate(unit, countWithTrained(unit)) < most
        }
        .foreach { case (unit, _) =>
          val accepted =
            if (Zerg.Larva(maker)) maker.bwapiUnit.morph(unit.bwapiType)
            else maker.bwapiUnit.train(unit.bwapiType)
          if (accepted) {
            minerals -= unit.mineralPrice
            gas -= unit.gasPrice
            supply -= unit.supplyRequired400 * unit.copiesProduced
            counts(unit) += unit.copiesProduced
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
  private def nextOther: Option[(Int, String)] = others
    .filter(other => With.units.ours.count(_.unitClass.isWorker) >= othersFrom.getOrElse(other, 0))
    .find { case (count, what) =>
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

  /** What is next of "others", and whether the money is kept for it or for a standing order's building. */
  private def wants: (Option[(Int, String)], Boolean) = {
    val next   = nextOther
    val prices =
      next.map { case (_, what) => priceOf(what) }.filter(_ => next.exists(o => possible(o._2))).toSeq ++
        StandingOrder.wanted.map(building => (building.mineralPrice, building.gasPrice))
    val saving = prices.exists { case (minerals, gas) =>
      With.self.minerals < minerals || With.self.gas < gas
    }
    (next, saving)
  }

  private var stepsAt = -1

  /** The steps, once a frame. */
  def askSteps(plan: CampaignGameplan): Unit = if (banking) {
    if (stepsAt != With.frame) {
      stepsAt = With.frame
      standIn.foreach(plan.get(bankArmy, _))
    }
  } else if (stepsAt != With.frame) {
    stepsAt = With.frame
    requestSteps(plan, wants._2)
  }

  /** Asks the game plan for everything, once a frame. */
  def request(plan: CampaignGameplan): Unit = {
    // Workers go back to the minerals while gas lies unused
    if (hoard || expand && With.self.minerals < 300) plan.gasLimitCeiling(gasMost)
    // An army that needs no gas, such as Zealots only, leaves it to the upgrades
    if (
      expand && (Campaign.limits.any || With.self.isTerran) && allowed.nonEmpty &&
      allowed.forall(_._1.gasPrice == 0)
    )
      plan.gasLimitCeiling(250)

    val (next, saving) = wants

    askSteps(plan)
    next.foreach { case (_, what) => makeOther(what) }
    roomForFlyers = With.self.isZerg && With.frame > 24 * 60 * 20 && With.self.supplyUsed400 >= 280 &&
      Campaign.canMake(Zerg.Mutalisk) &&
      (plan match {
        case mission: MissionPlanner => mission.someByAir
        case _                       => false
      })
    if (roomForFlyers && !With.units.ours.exists(u => u.complete && u.isAny(Zerg.Spire, Zerg.GreaterSpire))) {
      roomForFlyers = false // No room is kept until the Spire stands, or larvae lie idle
      plan.get(1, Zerg.Lair)
      plan.get(1, Zerg.Spire)
    }
    if (roomForFlyers && !saving && !allowed.exists(_._1 == Zerg.Mutalisk)) plan.pump(Zerg.Mutalisk, 24)
    // The rest of the gas goes to Mutalisks once what is left stands where nobody can walk
    val flying = With.self.isZerg && Campaign.canMake(Zerg.Mutalisk) &&
      (plan match {
        case mission: MissionPlanner => mission.onlyByAir
        case _                       => false
      })
    if (!saving && flying) plan.pump(Zerg.Mutalisk, 200)
    if (!saving && !hiveWaits) allowed.foreach { case (unit, most) =>
      plan.pump(unit, if (unit == Protoss.HighTemplar && Economy.spareGas) most + 8 else mostOf(unit, most))
    }
    if (!saving && !hiveWaits) useIdle()
    if (!next.exists(_._2 == "Terran_Nuclear_Silo")) trainScvs()
  }

  /** Sunken or Spore Colonies: a Creep Colony that is there already, wherever the mission put it, is used first. */
  private def colonies(
      plan: CampaignGameplan,
      wanted: Int,
      unit: UnitClass,
      bases: Seq[Base],
      used: mutable.HashSet[Int]
  ): Unit = {
    var ready = 0
    bases.foreach(base =>
      base.townHall.filter(_.openForBusiness).foreach(hall => {
        val near = With.units.ours
          .filter(ours =>
            ours.isAny(unit, Zerg.CreepColony)
              && ours.pixelDistanceCenter(hall) < 32 * 15
              && !used.contains(ours.id)
          )
          .toVector
        val short = wanted - near.count(unit(_))
        val creep = near.filter(Zerg.CreepColony(_)).take(Math.max(0, short))
        used ++= creep.map(_.id)
        ready += creep.count(_.complete)
        if (short > creep.size) {
          val query = new PlacementQuery(Zerg.CreepColony)
            .requireBase(base)
            .requireLabelYes()
            .preferLabelYes(PlaceLabels.Defensive)
          val existing = With.units.ours.count(colony =>
            Zerg.CreepColony(colony) && query.acceptExisting(colony.tileTopLeft)
          )
          plan.get(existing + 1, Zerg.CreepColony, query) // One at a time
        }
      })
    )
    if (ready > 0) plan.get(With.units.ours.count(unit(_)) + ready, unit)
  }

  /** When the Hive last had something to research that is usually a Lair's. The planner looks for a Lair and would wait
    * for ever, though a Hive researches the same.
    *
    * The price is kept back from the army, which would otherwise take all the gas.
    */
  private var hiveWishes         = -1000
  private def hiveWaits: Boolean = With.framesSince(hiveWishes) < 24

  private def hiveDoes(upgrade: ProxyBwapi.Upgrades.Upgrade): Boolean = With.self.isZerg &&
    upgrade.whatUpgrades == Zerg.Lair && !With.units.ours.exists(Zerg.Lair(_)) && !upgrade(With.self) &&
    With.units.ours.find(unit => Zerg.Hive(unit) && unit.complete).exists(hive => {
      if (!hive.upgrading) hiveWishes = With.frame
      if (
        !hive.upgrading && With.frame % 24 < 6 && With.self.minerals >= upgrade.mineralPrice(1) &&
        With.self.gas >= upgrade.gasPrice(1) && hive.bwapiUnit.upgrade(upgrade.bwapiType)
      ) With.logger.debug(f"CAMPAIGN the Hive researches $upgrade")
      true
    })

  /** With a free site and Hatcheries enough for the bases we have, the next one goes there: more of them at home would
    * take the money of the second base while larvae lie idle.
    */
  def baseFirst(plan: CampaignGameplan): Boolean = Economy.guarded.isDefined ||
    expand && plan.miningBases > 0 && plan.miningBases < 3 &&
    With.units.ours.count(_.unitClass.isTownHall) >= (if (With.geography.sitesOurs.nonEmpty) 1 else 2) +
    2 * plan.miningBases + Economy.barren.size

  /** @param saving whether to ask for nothing after the step [0, "others"] */
  private def requestSteps(plan: CampaignGameplan, saving: Boolean): Unit = {
    // Without gas a step of Dragoons would hold up everything behind it: Zealots will do
    val noGas = (
      expand
        && With.self.gas < 50
        && !With.units.ours.exists(unit => With.self.gasClass(unit) && unit.complete)
        && Campaign.canMake(plain)
    )

    /** Creep Colonies already counted for a base. */
    val used = new mutable.HashSet[Int]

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

    def defences(count: Int, defence: UnitClass): Unit =
      if (
        defence != Terran.MissileTurret || With.units.ours.exists(u => Terran.EngineeringBay(u) && u.complete)
      ) With.geography.ourBases
        .filterNot(Economy.barren.contains)
        .filter(_.townHall.exists(hall =>
          hall.openForBusiness &&
            With.units.ours.count(u => defence(u) && u.pixelDistanceCenter(hall) < 32 * 15) < count
        ))
        .foreach(plan.buildDefensesAtBase(count, defence, Seq.empty, _))

    /** With minerals to spare every geyser we have is wanted, and an exhausted one gives a quarter. */
    def geysers(count: Int, gas: UnitClass): Unit = {
      lazy val spent = With.units.ours.count(u => gas(u) && u.complete && u.resourcesLeft <= 0)
      plan.pumpGasPumps(
        if (With.self.isProtoss) count
        else if (!hoard && With.self.minerals > 1000 && With.self.gas < 200) 400
        else count + spent
      )
    }

    // Larvae are what a Zerg army is made of, so a step of Hatcheries need not wait for new bases. A Lair or Hive
    // counts as one. With larvae lying idle it is minerals that are short, and another Hatchery only takes 300 more.
    // Nor does one of the last few Drones become a Hatchery
    def hatcheries(count: Int): Unit = {
      val idle = With.units.ours.count(larva => Zerg.Larva(larva) && Economy.atMine(larva))
      if (!baseFirst(plan) && idle < 5 && With.units.ours.count(_.unitClass.isWorker) >= 4)
        plan.fillMacroHatches(
          count + Economy.barren.size - With.units.ours.count(_.isAny(Zerg.Lair, Zerg.Hive))
        )
    }

    val now = if (saving && steps.exists(_._1 == 0)) steps.takeWhile(_._1 > 0) else steps
    now.zipWithIndex.filter(_._1._1 > 0).foreach {
      case (_, index) if techs.exists(_._1 == index) =>
        plan.get(Techs.get(techs.find(_._1 == index).get._2))
      case ((_, Left(upgrade)), _) if hiveDoes(upgrade)                                =>
      case ((_, Right(unit)), _) if hiveWaits && unit.gasPrice > 0 && !unit.isBuilding =>
      case ((level, Left(upgrade)), _)                                                 =>
        plan.get(upgrade, if (With.self.isProtoss) level else Math.min(level, Campaign.mostLevels(upgrade)))
      case ((count, Right(unit)), index) =>
        if (unit == Protoss.PhotonCannon) cannons(count, everywhere = each(index))
        else if (unit == Zerg.SunkenColony || unit == Zerg.SporeColony) {
          val bases =
            if (each(index)) With.geography.ourBases.filterNot(Economy.barren.contains)
            else Seq(With.geography.ourMain)
          colonies(plan, count, unit, bases, used)
        }
        // A Bunker or Turret the mission placed counts as well
        else if ((unit == Terran.Bunker || unit == Terran.MissileTurret) && each(index)) defences(count, unit)
        else if (unit.isGas) geysers(count, unit)
        else if (unit == Zerg.Hatchery) hatcheries(count)
        else if (unit.isWorker && With.self.isZerg) plan.get(plan.workersWanted(maximumTotal = count), unit)
        // More Gateways than the bases can feed only take money from the army
        else if (unit == Protoss.Gateway && expand && With.self.minerals < 800)
          plan.getWorking(Math.min(count, 2 + gatesPerBase * Math.max(1, plan.miningBases)), unit)
        else if ((unit == Terran.Barracks || unit == Terran.Factory) && expand && With.self.minerals < 800)
          plan.get(Math.min(count, 1 + 2 * Math.max(1, plan.miningBases)), unit)
        else if (unit == Terran.Barracks && gasStarved) plan.get(Math.max(count, 6), unit)
        else if (unit.isBuilding) plan.getWorking(count, unit)
        else if (noGas && (if (With.self.isProtoss) unit == Protoss.Dragoon else unit.gasPrice > 0))
          plan.get(Math.min(count, 8), plain)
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

  /** From "onlyAt": [x, y]. For the first two minutes only the larvae near there are used: in some missions the other
    * Hatcheries are lost whatever we do, and all that hatches at them.
    */
  private var onlyAt: Option[Mathematics.Points.Tile]      = None
  def early: Boolean                                       = onlyAt.isDefined && With.frame < 24 * 120
  def usable(larva: ProxyBwapi.UnitInfo.UnitInfo): Boolean =
    !early || onlyAt.forall(_.center.pixelDistance(larva.pixel) < 32 * 15)

  def read(plan: Option[Json]): Option[Production] = plan
    .flatMap(options => Option(options.at("production")))
    .map(json => {
      onlyAt = Goal.tiles(json.at("onlyAt")).headOption
      new Production(json)
    })
}
