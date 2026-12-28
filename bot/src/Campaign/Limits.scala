package Campaign

import bwapi.{TechType, UnitCommandType, UnitType}
import mjson.Json

import scala.collection.JavaConverters._

/** Which units may do one action. Workers and buildings always may, unless `never` names them.
  *
  * @param only  the units allowed, or None if there is no such list
  * @param never the units refused
  */
case class Rule(only: Option[Set[UnitType]], never: Set[UnitType]) {
  def limited: Boolean = only.isDefined || never.nonEmpty

  def allows(unit: UnitType): Boolean = (
    !never.contains(unit)
      && (only.forall(_.contains(unit)) || unit.isWorker || unit.isBuilding)
  )
}

/** The hard limits of one run: which units may be built, may move and may attack.
  *
  * It needs no running game, so it can be tested alone (tests/Campaign/LimitsCheck.scala).
  */
class Limits(val build: Rule, val move: Rule, val attack: Rule) {
  import Limits._

  def any: Boolean = build.limited || move.limited || attack.limited

  /** Whether it is any use to have this unit in an army: it may walk, and fight if it is a fighter. Workers have
    * other work.
    */
  def usable(unit: UnitType): Boolean = (
    (unit.isBuilding || move.allows(unit))
      && (unit.isWorker || !(unit.canAttack || stormers.contains(unit)) || attack.allows(unit))
  )

  /** The decision for one command.
    *
    * @param actor  the unit that gets the command
    * @param made   the unit that a build, train or morph command makes
    * @param target the unit that the command is aimed at
    */
  def allows(
      actor: UnitType,
      command: UnitCommandType,
      made: UnitType = UnitType.None,
      target: UnitType = UnitType.None,
      targetIsEnemy: Boolean = false,
      tech: TechType = TechType.None
  ): Boolean = {
    val makes   = made != UnitType.None && !ammunition.contains(made)
    val attacks = (
      attackCommands.contains(command)
        || (command == UnitCommandType.Right_Click_Unit && targetIsEnemy)
        || (spellCommands.contains(command) && !harmless.contains(tech))
    )
    val moves = !actor.isBuilding && !stationary.contains(command)
    // A rally point walks new units out without any further command
    val rallies = command == UnitCommandType.Set_Rally_Position || command == UnitCommandType.Set_Rally_Unit
    // Picking a unit up moves it, and a transport also does so when it right-clicks one
    val carries = target != UnitType.None && (
      command == UnitCommandType.Load
        || command == UnitCommandType.Right_Click_Unit
        && !targetIsEnemy
        && !actor.isBuilding
        && actor.spaceProvided > 0
        && !target.isBuilding
    )
    // It moves whoever is there
    val recalls = spellCommands.contains(command) && tech == TechType.Recall
    // Two Templar make one Archon, which no command names
    val merged = if (spellCommands.contains(command)) merges.get(tech) else scala.None

    (!makes || build.allows(made)) &&
    merged.forall(build.allows) &&
    (!recalls || !move.limited) &&
    (!attacks || attack.allows(actor)) &&
    (!moves || move.allows(actor)) &&
    (!rallies || !move.limited) &&
    (!carries || move.allows(target))
  }
}

object Limits {
  import UnitCommandType._

  private val ammunition     = Set(UnitType.Protoss_Scarab, UnitType.Protoss_Interceptor)
  private val attackCommands = Set(Attack_Move, Attack_Unit, Patrol)
  private val spellCommands  = Set(Use_Tech, Use_Tech_Position, Use_Tech_Unit)
  private val harmless       = Set(
    TechType.Archon_Warp,
    TechType.Dark_Archon_Meld,
    TechType.Hallucination,
    TechType.Recall,
    TechType.Healing,
    TechType.Restoration,
    TechType.Defensive_Matrix
  )

  private val merges = Map(
    TechType.Archon_Warp      -> UnitType.Protoss_Archon,
    TechType.Dark_Archon_Meld -> UnitType.Protoss_Dark_Archon
  )

  // They have no weapon, but their storms count as attacks
  private val stormers = Set(UnitType.Protoss_High_Templar, UnitType.Hero_Tassadar)

  // Everything not listed here can make a unit walk or fly
  private val stationary = Set(
    Build_Addon,
    Train,
    Morph,
    Research,
    Upgrade,
    Set_Rally_Position,
    Set_Rally_Unit,
    Hold_Position,
    Stop,
    Burrow,
    Unburrow,
    Cloak,
    Decloak,
    Siege,
    Unsiege,
    Unload,
    Unload_All,
    Halt_Construction,
    Cancel_Construction,
    Cancel_Addon,
    Cancel_Train,
    Cancel_Train_Slot,
    Cancel_Morph,
    Cancel_Research,
    Cancel_Upgrade,
    None
  )

  val free: Limits =
    new Limits(Rule(scala.None, Set.empty), Rule(scala.None, Set.empty), Rule(scala.None, Set.empty))

  /** "Hero_Fenix_Zealot" and "Fenix (Zealot)" are both "fenixzealot". */
  private def simple(text: String): String =
    text.toLowerCase
      .replaceAll("[^a-z0-9]", "")
      .replaceAll("^(protoss|terran|zerg|hero)", "")

  private lazy val types: Vector[UnitType] = UnitType.values.toVector.filterNot(Set(
    UnitType.None,
    UnitType.Unknown,
    UnitType.AllUnits,
    UnitType.Men,
    UnitType.Buildings,
    UnitType.Factories
  ).contains)

  /** "Zealot" is the ordinary Zealot; "Fenix" is every form of that hero. An unknown name is an error. */
  def named(name: String): Set[UnitType] = {
    val wanted = simple(name)
    val exact  = types.filter(unit => simple(unit.toString) == wanted).toSet
    val heroes = types
      .filter(unit => unit.isHero && wanted.nonEmpty && simple(unit.toString).startsWith(wanted))
      .toSet
    val output = if (exact.nonEmpty) exact else heroes
    if (output.isEmpty) throw new IllegalArgumentException("Unknown unit in limits: " + name)
    output
  }

  private def units(json: Json): Set[UnitType] =
    json.asJsonList.asScala.flatMap(name => named(name.asString)).toSet

  /** Reads {"build": {"only": [names], "never": [names]}, "move": ..., "attack": ...}. Every part may be missing. An
    * unknown word is an error, so that a misspelt limit cannot pass unnoticed.
    */
  def parse(json: Json): Limits = {
    val actions = Set("build", "move", "attack")
    json.asJsonMap.keySet.asScala.filterNot(actions.contains).foreach(key =>
      throw new IllegalArgumentException("Unknown action in limits: " + key)
    )

    def rule(action: String): Rule = {
      val lists = json.at(action)
      if (lists == null) return Rule(scala.None, Set.empty)
      lists.asJsonMap.keySet.asScala.filterNot(Set("only", "never").contains).foreach(key =>
        throw new IllegalArgumentException(f"Unknown key in limits for $action: $key")
      )
      Rule(
        Option(lists.at("only")).map(units),
        Option(lists.at("never")).map(units).getOrElse(Set.empty)
      )
    }
    new Limits(rule("build"), rule("move"), rule("attack"))
  }
}
