package Campaign

import bwapi.{UnitType, UpgradeType}
import mjson.Json

/** The Zerg build list for what a mission allows, and which of several ways to win is chosen first. */
object ZergStepsTest extends App {
  import UnitType._

  /** As Campaign.canMake: allowed, with everything it needs. */
  def can(forbidden: Set[UnitType], seen: Set[UnitType] = Set.empty)(u: UnitType): Boolean = seen(u) ||
    !forbidden(u) && u.requiredUnits.keySet.toArray(Array.empty[UnitType]).forall(can(forbidden, seen + u)(_))
  def steps(
      forbidden: Set[UnitType],
      levels: UpgradeType => Int = _.maxRepeats,
      flyers: Boolean = false
  ): Vector[(Int, String)] = AutoPlan.zergSteps(can(forbidden)(_), levels, flyers)

  // Among the Ruins
  val first = steps(Set(
    Zerg_Ultralisk,
    Zerg_Mutalisk,
    Zerg_Guardian,
    Zerg_Queen,
    Zerg_Defiler,
    Zerg_Scourge,
    Zerg_Lair,
    Zerg_Nydus_Canal,
    Zerg_Defiler_Mound,
    Zerg_Greater_Spire,
    Zerg_Queens_Nest,
    Zerg_Ultralisk_Cavern,
    Zerg_Spire
  ))
  println(first.mkString(" "))
  val names = first.map(_._2).toSet
  assert(names("Zerg_Spawning_Pool") && names("Zerg_Hydralisk_Den") &&
    names("Zerg_Extractor")) // The first two are part of the victory
  assert(first.indexWhere(_._2 == "Zerg_Extractor") < first.indexWhere(_._2 == "Zerg_Hydralisk_Den"))
  assert(Seq(
    "Zerg_Lair",
    "Zerg_Spire",
    "Zerg_Mutalisk",
    "Zerg_Hive",
    "Zerg_Ultralisk",
    "Pneumatized_Carapace",
    "Chitinous_Plating",
    "Zerg_Spore_Colony"
  ).forall(!names(_)))
  assert(names("Muscular_Augments") && first.contains((1, "Zerg_Missile_Attacks")) &&
    !first.contains((2, "Zerg_Missile_Attacks"))) // The second level needs a Lair
  println("PASS Zerg01 gets a Pool, a Den and gas, and nothing it may not make")

  val all = steps(Set.empty, flyers = true).map(_._2)
  assert(all.indexOf("Zerg_Lair") < all.indexOf("Zerg_Spire") &&
    all.indexOf("Zerg_Hive") < all.indexOf("Zerg_Ultralisk") && all.contains("Zerg_Spore_Colony"))
  assert(!steps(Set.empty, _ => 0).exists(s => UpgradeType.values.exists(_.toString == s._2)))
  assert(steps(Set(Zerg_Hydralisk)).forall(_._2 != "Zerg_Hydralisk_Den") &&
    steps(Set(Zerg_Hydralisk)).contains((16, "Zerg_Zergling")))
  assert(!steps(Set(Zerg_Mutalisk)).exists(_._2 == "Zerg_Spire"))
  println("PASS tech in order, no forbidden upgrades, Zerglings without Hydralisks")

  val fly = AutoPlan.zergSteps(can(Set.empty)(_), _.maxRepeats, flyers = false, wings = true).map(_._2)
  assert(fly.indexOf("Zerg_Lair") < fly.indexOf("Zerg_Spire") &&
    fly.indexOf("Zerg_Spire") < fly.indexOf("Zerg_Mutalisk") && !fly.contains("Zerg_Hydralisk") &&
    fly.contains("Zerg_Flyer_Attacks"))
  println("PASS an army of Mutalisks")

  def goal(kind: String): Goal = Goal(Json.`object`("type", kind))
  assert(Seq("destroy", "kill", "bring", "rescue", "build", "carry", "wait", "alone").forall(goal(_).known) &&
    Seq("unknown", "hoard", "own").forall(!goal(_).known))
  println("PASS a goal the bot cannot read is told apart")

  def kinds(brief: String, planned: Boolean = false): Seq[Seq[String]] =
    Goal.ways(Json.read(brief), planned).map(_.map(_.kind))
  val old = """"plans":[[{"type":"destroy","unit":"buildings"}]]"""
  assert(kinds(s"{$old}") == Seq(Seq("destroy")))
  assert(
    kinds(s"""{$old,"newPlans":[[{"type":"destroy","unit":"buildings"},{"type":"build","unit":142}]]}""") ==
      Seq(Seq("destroy", "build"))
  )
  assert(kinds(
    s"""{$old,"newPlans":[[{"type":"destroy","unit":"buildings"},{"type":"build","unit":142}]]}""",
    planned = true
  ) == Seq(Seq("destroy")))
  assert(kinds(s"""{$old,"newPlans":[[{"type":"own","unit":108}]]}""") == Seq(Seq("destroy")))
  println("PASS new goals are used when we can do all of a way, and a plan file comes before them")

  def at(stage: Int): Goal = Goal(Json.read(s"""{"type":"wait","seconds":5,"stage":$stage}"""))
  assert(Goal.next(Vector(at(2), at(1), at(1), at(3))).map(_.stage) == Vector(1, 1) &&
    Goal.next(Vector.empty).isEmpty)
  println("PASS only the lowest stage is open")
}
