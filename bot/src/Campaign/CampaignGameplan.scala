package Campaign

import Gameplans.All.GameplanImperative
import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile}
import ProxyBwapi.Races.Protoss
import ProxyBwapi.UnitClasses.UnitClass
import ProxyBwapi.UnitInfo.FriendlyUnitInfo
import Utilities.UnitFilters.{IsBuilding, IsWarrior, IsWorker}

/** Shared tools for mission plans. Plans set blackboard keys and request production; they never command units. */
abstract class CampaignGameplan extends GameplanImperative {

  /** Where to keep the screen, when a mission script must be kept waiting. */
  def holdScreenOn: Option[Pixel] = None

  /** Where the last scene of the mission plays. Its script moves the screen there before it stops the game, and
    * meanwhile the hero who has come to the last beacon can still be killed. So we look there already when he comes.
    */
  def scene: Option[Pixel] = None

  /** Units squads must leave alone, such as a hero who has to survive. */
  def keepOut(unit: FriendlyUnitInfo): Boolean = false

  /** One the mission may not lose. */
  def treasured(unit: FriendlyUnitInfo): Boolean = false

  /** Called when the plan was changed in the middle of the game (Branch.scala). */
  def planChanged(): Unit = {}

  protected def tile(x: Int, y: Int): Pixel = Tile(x, y).center

  /** Asked for every unit, so counted once a frame. A town hall without workers or money for one, such as the Hives we
    * rescue in Brood War Zerg mission 1, is no base: the army must not wait there to grow.
    */
  protected def haveBase: Boolean = {
    if (hallsAt != With.frame) {
      hallsAt = With.frame
      halls = With.units.ours.exists(_.unitClass.isTownHall) &&
        (With.self.isProtoss || With.self.minerals >= 50 ||
          With.units.ours.exists(u => u.unitClass.isWorker || ProxyBwapi.Races.Zerg.Egg(u)))
    }
    halls
  }

  private var hallsAt = -1
  private var halls   = false

  protected def army: Vector[FriendlyUnitInfo] =
    With.units.ours.filter(unit => IsWarrior(unit) && Campaign.mayRecruit(unit)).toVector

  /** How big the army is, in Zealots or Dragoons, which take two supply each: a Hydralisk counts half, a Zergling a
    * quarter.
    */
  protected def mass: Int =
    if (With.self.isProtoss) army.size else army.map(_.unitClass.supplyRequired400).sum / 4

  protected def armyCenter: Pixel =
    if (army.isEmpty) With.geography.home.center else Maff.exemplar(army.map(_.pixel))

  // How the army gets on with its way, for goTo(): where it goes, how near it came, when it last came nearer, and
  // how far it was when it began to press on
  private var bound: Pixel              = Pixel(0, 0)
  private var nearest: Double           = Double.MaxValue
  private var advanced: Int             = 0
  private var pressFrom: Option[Double] = None

  /** Send the army. A careful squad can hover before a defended choke for ever, and a mission has no other way on.
    * So after making no progress for a while (time for shields to recharge) it presses on whatever the odds,
    * until it has broken through: 20 tiles nearer, or somewhere new to go.
    */
  def goTo(place: Pixel, boldness: Double = 1.0, patienceSeconds: Int = 45): Unit = {
    val pixel    = Jumps.toward(armyCenter, place)
    val distance = armyCenter.groundPixels(pixel)
    val moved    = pixel.pixelDistance(bound) > 32 * 8
    if (moved || distance < nearest - 32 * 4) {
      bound = pixel
      nearest = distance
      advanced = With.frame
    }
    if (moved || pressFrom.exists(distance < _ - 32 * 20)) pressFrom = None
    if (pressFrom.isEmpty && With.framesSince(advanced) > 24 * patienceSeconds) pressFrom = Some(distance)
    With.blackboard.pressOn.set(pressFrom.isDefined)
    aggression(boldness)
    With.blackboard.attackDestination.set(Some(pixel))
    attack()
  }

  private def isCaster(unit: FriendlyUnitInfo): Boolean =
    Protoss.HighTemplar(unit) || unit.unitClass.bwapiType == bwapi.UnitType.Hero_Tassadar

  private var restingAt: Option[Pixel] = None

  /** For how many frames we have waited for somebody who fell behind. */
  private var gathering: Int   = 0
  private var luringSince: Int = -100000
  private var lastDanger: Int  = -100000

  /** A small party with a storm ready lets the enemy come to it in a clump, rather than run in. For ten seconds at
    * most, in case nobody comes.
    */
  private def lure(): Boolean = {
    val casters = With.units.ours
      .filter(unit =>
        unit.complete
          && unit.energyMax > 0
          && unit.energy >= Protoss.PsionicStorm.energyCost
          && isCaster(unit)
      )
      .toVector
    val near = With.units.enemy.exists(enemy =>
      enemy.visible
        && !enemy.unitClass.isBuilding
        && enemy.canAttack
        && casters.exists(_.pixelDistanceCenter(enemy) < 32 * 13)
    )
    if (!With.self.hasTech(Protoss.PsionicStorm) || casters.isEmpty || army.size > 8 || !near) return false
    if (With.framesSince(lastDanger) > 24 * 5) luringSince = With.frame
    lastDanger = With.frame
    if (With.framesSince(luringSince) > 24 * 10) return false
    status("Luring")
    With.blackboard.pressOn.set(false)
    With.blackboard.attackDestination.set(Some(casters.head.pixel))
    aggression(0.5)
    attack()
    true
  }

  /** Units that cannot be replaced should start each fight whole and together. When nobody is near and shields are
    * low, a caster lacks the energy for a storm, or someone has fallen behind, wait.
    *
    * @return whether we are waiting
    */
  protected def rest(): Boolean = lure() || {
    val units = With.units.ours
      .filter(unit =>
        !unit.unitClass.isBuilding && unit.complete && Campaign.limits.usable(unit.unitClass.bwapiType)
      )
      .toVector
    val center = armyCenter
    // A party without shields has none to wait for
    val most    = units.map(_.unitClass.maxShields).sum
    val shields = if (most == 0) 1.0 else units.map(_.shieldPoints).sum.toDouble / most
    // Three storms' worth before setting out; stop again below two
    val drained = With.self.hasTech(Protoss.PsionicStorm) && units.exists(unit =>
      isCaster(unit) && unit.energy < Math.min(
        unit.energyMax - 5,
        (if (restingAt.isEmpty) 2 else 3) * Protoss.PsionicStorm.energyCost
      )
    )
    val danger = With.units.enemy.exists(enemy =>
      enemy.visible
        && !enemy.unitClass.isBuilding
        && enemy.canAttack
        && units.exists(_.pixelDistanceCenter(enemy) < 32 * 12)
    )
    // Someone much farther away is not a straggler but on another errand, and nobody is waited for longer than 20
    // seconds
    val spread = units
      .map(_.pixelDistanceCenter(restingAt.getOrElse(center)))
      .filter(_ < 32 * 25)
      .reduceOption(_ max _)
      .getOrElse(0.0)
    gathering = if (spread < 32 * 3) 0 else gathering + 1
    val apart = spread > 32 * (if (restingAt.isEmpty) 6 else 4) && gathering < 24 * 20
    val weary = drained || shields < (if (restingAt.isEmpty) 0.7 else 0.97)
    if (danger || !(apart || weary)) restingAt = None
    else if (restingAt.isEmpty) restingAt = Some(center)
    restingAt.foreach(spot => {
      advanced = With.frame
      With.blackboard.attackDestination.set(Some(spot))
      status("Resting")
      attack()
    })
    restingAt.isDefined
  }

  /** The nearest enemy building we know of, else a place it is known to be, else somewhere not seen lately. */
  protected def nextTarget(places: Pixel*): Pixel = {
    val from      = armyCenter
    val buildings = With.units.enemy.filter(unit => IsBuilding(unit) && unit.likelyStillThere)
    Maff.minBy(buildings.map(_.pixel))(from.groundPixels)
      .orElse(places.find(place => With.framesSince(place.tile.lastSeen) > 24 * 60 * 3))
      .orElse(Maff.minBy(
        With.geography.bases
          .filter(base => With.framesSince(base.lastFrameScoutedByUs) > 24 * 120)
          .map(_.heart.center)
      )(from.groundPixels))
      .getOrElse(With.scouting.enemyHome.center)
  }

  /** Missions hand over buildings without power. They count as built but make nothing, so ask for that many more. */
  def getWorking(quantity: Int, building: UnitClass): Unit = {
    val dead = With.units.ours.count(unit => building(unit) && unit.complete && !unit.powered)
    get(quantity + dead, building)
  }

  /** Gateways beyond those asked for, while money is left over. */
  private var spare = 0

  /** Gateway army from whatever the mission and the limits allow. */
  protected def gatewayArmy(gateways: Int): Unit = if (With.self.isProtoss) {
    val dragoons = Campaign.canMake(Protoss.Dragoon)
    val zealots  = Campaign.canMake(Protoss.Zealot)
    getWorking(1, Protoss.Gateway)
    if (dragoons) {
      pumpGasPumps(1)
      getWorking(1, Protoss.CyberneticsCore)
      get(Protoss.DragoonRange)
    }
    // Against the Guardians and the Overlords full of troops that come to a fortress. A standing order keeps them there
    if (
      With.blackboard.garrison().isDefined && Campaign.canMake(Protoss.Corsair) &&
      With.blackboard.orders().exists(_.kinds("Protoss_Corsair"))
    ) {
      getWorking(1, Protoss.Stargate)
      get(6, Protoss.Corsair)
    }
    // Pumping books all the money for minutes ahead, so what is requested after it never comes. Ask first for as many
    // Gateways as the workers can keep busy, and for upgrades once there is an army to use them.
    getWorking(Math.min(gateways, units(IsWorker) / 4), Protoss.Gateway)
    if (units(Protoss.Gateway) >= 3 && army.size >= 12) {
      getWorking(1, Protoss.Forge)
      upgradeContinuously(Protoss.GroundDamage)
    }
    if (dragoons && (!zealots || units(Protoss.Dragoon) < 2 * units(Protoss.Zealot))) pump(Protoss.Dragoon)
    // A fortress is attacked by Guardians and Mutalisks in the end: no Zealots while there is gas for Dragoons
    if (zealots && !(dragoons && With.blackboard.garrison().isDefined && With.self.gas >= 150))
      pump(Protoss.Zealot)
    if (dragoons) pump(Protoss.Dragoon)
    if (have(Protoss.Forge) && With.blackboard.garrison().isEmpty)
      buildCannonsAtBases(if (With.units.countOurs(Protoss.Gateway) >= 4) 4 else 2)
    // Money left over buys more places to spend it
    if (With.self.minerals > 700 && units(Protoss.Gateway) >= gateways / 2 && With.frame > 24 * 60)
      spare = Math.max(spare, Math.min(8, With.self.minerals / 350))
    getWorking(gateways + spare, Protoss.Gateway)
    if (!dragoons) pumpGasPumps(1)
    getWorking(1, Protoss.Forge)
    upgradeContinuously(Protoss.GroundDamage)
    upgradeContinuously(Protoss.GroundArmor)
    if (spare > 0 && zealots && Campaign.canMake(Protoss.CitadelOfAdun)) {
      getWorking(1, Protoss.CitadelOfAdun)
      get(Protoss.ZealotSpeed)
    }
  }
}
