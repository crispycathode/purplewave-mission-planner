package Campaign

import bwapi.{UnitType, UpgradeType}

/** The Terran build list for what a mission allows. */
object TerranStepsTest extends App {
  import UnitType._
  def can(forbidden: Set[UnitType], seen: Set[UnitType] = Set.empty)(u: UnitType): Boolean = seen(u) ||
    !forbidden(u) && u.requiredUnits.keySet.toArray(Array.empty[UnitType]).forall(can(forbidden, seen + u)(_))
  def steps(
      forbidden: Set[UnitType],
      levels: UpgradeType => Int = _.maxRepeats,
      flyers: Boolean = false
  ): Vector[(Int, String)] = AutoPlan.terranSteps(can(forbidden)(_), levels, _ => true, flyers)

  // Wasteland
  val first = steps(Set(
    Terran_Refinery,
    Terran_Academy,
    Terran_Factory,
    Terran_Starport,
    Terran_Science_Facility,
    Terran_Engineering_Bay,
    Terran_Armory,
    Terran_Missile_Turret,
    Terran_Bunker,
    Terran_Firebat,
    Terran_Ghost
  ))
  assert(first.map(_._2).toSet == Set("Terran_SCV", "Terran_Barracks", "Terran_Marine"))
  println("PASS Terran01 gets Barracks and Marines and nothing else")

  // Desperate Alliance: infantry, with its upgrades
  val foot = steps(Set(
    Terran_Siege_Tank_Tank_Mode,
    Terran_Goliath,
    Terran_Starport,
    Terran_Science_Facility,
    Terran_Armory,
    Terran_Ghost
  )).map(_._2)
  assert(foot.contains("Terran_Bunker") && foot.contains("U_238_Shells") && foot.contains("Stim_Packs") &&
    !foot.contains("Terran_Factory") && !foot.contains("Terran_Machine_Shop"))
  println("PASS infantry only where vehicles are forbidden")

  val all = steps(Set.empty, flyers = true).map(_._2)
  assert(all.indexOf("Terran_Factory") < all.indexOf("Terran_Machine_Shop") &&
    all.indexOf("Terran_Machine_Shop") < all.indexOf("Terran_Siege_Tank_Tank_Mode") &&
    all.indexOf("Terran_Armory") < all.indexOf("Terran_Goliath"))
  assert(Seq("Terran_Medic", "Terran_Valkyrie", "Charon_Boosters").forall(!all.contains(_)))
  println("PASS tech in order, nothing from Brood War")
}
