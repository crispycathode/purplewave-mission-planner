package Campaign

import Lifecycle.With
import Mathematics.Points.{Pixel, Tile}
import Micro.Actions.Action
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Tactics.Tactic
import bwapi.{Order => Doing, TechType, UnitType}
import mjson.Json

import scala.collection.mutable

/** From "bombard" in plans/<mission>.json: {"from": [[x,y],...], "target": [x,y], "tanks": 8, "guards": 8,
  * "eye": [x,y], "start": frame}.
  *
  * For enemy buildings on high ground where nobody can walk: once we have so many Siege Tanks they besiege the building
  * nearest to the target from the places below it. A Science Vessel at the "eye", or else a Comsat Station, lets them
  * see it. Goliaths and Marines stand by. Over when no enemy building stands within three tiles of the target.
  */
case class Bombard(from: Vector[Tile], target: Tile, tanks: Int, guards: Int, eye: Tile, start: Int)
object Bombard {
  var now: Option[Bombard] = None

  /** Its place, once it is destroyed: nobody can go there to see that it is empty, and the mission's goal waits for
    * that.
    */
  var fallen: Option[Tile]   = None
  private val crew           = new mutable.HashSet[FriendlyUnitInfo]
  private var last           = -1
  def read(plan: Json): Unit = now = Option(plan.at("bombard")).filter(_.isObject).map(j =>
    Bombard(
      Goal.tiles(j.at("from")),
      Goal.tiles(Json.array(j.at("target"))).head,
      j.at("tanks").asInteger,
      j.at("guards").asInteger,
      Goal.tiles(Json.array(j.at("eye"))).head,
      Option(j.at("start")).map(_.asInteger.intValue).getOrElse(0)
    )
  )

  def isTank(u: UnitInfo): Boolean = Set(
    UnitType.Terran_Siege_Tank_Siege_Mode,
    UnitType.Terran_Siege_Tank_Tank_Mode
  ).contains(u.unitClass.bwapiType)
  def isVessel(u: UnitInfo): Boolean     = u.unitClass.bwapiType == UnitType.Terran_Science_Vessel
  def prey(b: Bombard): Option[UnitInfo] = With.units.enemy.filter(e =>
    e.alive && e.unitClass.isBuilding && !e.flying && e.pixelDistanceCenter(b.target.center) < 96
  ).toVector.sortBy(e => (-e.unitClass.maxHitPoints, e.id)).headOption

  /** The crew stays the same until too few Tanks are left; then all go back to the army until there are enough again.
    */
  def members: collection.Set[FriendlyUnitInfo] = {
    if (last != With.frame) {
      last = With.frame
      crew --= crew.filterNot(u => u.alive && u.complete).toVector
      now.filter(With.frame >= _.start) match {
        case Some(b) if prey(b).isDefined =>
          val all = With.units.ours.filter(u =>
            u.complete && !u.loaded && u.canMove && !u.unitClass.isBuilding && !u.unitClass.isHero
          ).toVector
          val old                                                = crew.count(isTank)
          def add(is: FriendlyUnitInfo => Boolean, n: Int): Unit = crew ++= all.filter(u =>
            is(u) && !crew.contains(u)
          ).sortBy(_.pixelDistanceCenter(b.from.head.center)).take(n - crew.count(is))
          if (old == 0 && all.count(isTank) >= b.tanks || old > 0 && old * 3 >= b.tanks) {
            if (old == 0) With.logger.debug(
              f"CAMPAIGN bombard: ${b.tanks} Tanks set out for ${prey(b).get.unitClass} at ${prey(b).get.tile}"
            )
            add(isTank, b.tanks)
            add(isVessel, 1)
            add(u => u.unitClass.bwapiType == UnitType.Terran_Goliath, b.guards)
          } else crew.clear()
        case _ => if (crew.nonEmpty) {
            With.logger.debug("CAMPAIGN bombard: done")
            crew.clear()
            fallen = now.map(_.target)
          }
      }
    }
    crew
  }

  def takes(u: FriendlyUnitInfo): Boolean = now.isDefined && members.contains(u)
}

/** Carries out the blackboard's bombardment. */
class TacticBombard extends Tactic {
  private val told  = new mutable.HashMap[FriendlyUnitInfo, Int]
  private var swept = -1000
  private def tell(u: FriendlyUnitInfo, every: Int = 24)(f: => Unit): Unit =
    if (With.framesSince(told.getOrElse(u, -1000)) >= every) { told(u) = With.frame; f }

  override def units: Seq[FriendlyUnitInfo] =
    if (Campaign.active && Bombard.now.isDefined) Bombard.members.toSeq else Seq.empty

  override def launch(): Unit = if (Campaign.active) Bombard.now.foreach(b => {
    val crew  = Bombard.members.toVector.sortBy(_.id)
    val tanks = crew.filter(Bombard.isTank)
    if (tanks.nonEmpty) Bombard.prey(b).foreach(prey => {
      // All go first to where the first stands, and dig in together
      val post = tanks.indices.map(i => (tanks(i), b.from(i % b.from.size).center)).toMap
      val dug  = tanks.count(_.unitClass.bwapiType == UnitType.Terran_Siege_Tank_Siege_Mode)
      if (With.frame % 240 < 4) With.logger.debug(
        f"CAMPAIGN bombard: $dug of ${tanks.size} dug in, ${prey.unitClass} ${prey.hitPoints}, seen ${prey.visible}, " +
          crew.map(u => f"${u.unitClass} ${u.tile} ${u.hitPoints}").mkString("; ")
      )
      if (!prey.visible && 2 * dug >= tanks.size && With.framesSince(swept) > 200)
        With.units.ours.find(c =>
          c.complete && c.unitClass.bwapiType == UnitType.Terran_Comsat_Station && c.energy >= 50
        ).foreach(c => {
          swept = With.frame
          c.bwapiUnit.useTech(TechType.Scanner_Sweep, prey.pixel.bwapi)
        })
      crew.foreach(u =>
        u.intend(this).setCanFlee(false).setAction(
          if (post.contains(u)) new Gun(prey, post(u))
          else if (Bombard.isVessel(u)) new Stand(
            if (2 * dug >= tanks.size) b.eye.center
            else tanks.minBy(_.pixelDistanceCenter(b.from.head.center)).pixel,
            false
          )
          else new Stand(b.from((u.id * 7) % b.from.size).center, true)
        )
      )
    })
  })

  private class Stand(to: Pixel, fight: Boolean) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = tell(u)(
      if (u.pixelDistanceCenter(to) > 96) {
        if (fight) {
          if (u.bwapiUnit.isIdle || With.frame % 96 < 24 && !u.bwapiUnit.isAttackFrame)
            u.bwapiUnit.attack(to.bwapi)
        } else u.bwapiUnit.move(to.bwapi)
      }
    )
  }

  private class Gun(prey: UnitInfo, post: Pixel) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = {
      val body  = u.bwapiUnit
      val siege = body.getType == UnitType.Terran_Siege_Tank_Siege_Mode
      val near  = u.pixelDistanceCenter(post) < 80 ||
        u.pixelDistanceCenter(post) < 200 && u.pixelDistanceEdge(prey) < 32 * 11
      val foe = With.units.enemy.exists(e =>
        e.visible && !e.flying && e.canAttackGround && !e.unitClass.isWorker &&
          u.pixelDistanceEdge(e) < 32 * 11
      )
      if (body.getOrder == Doing.Sieging || body.getOrder == Doing.Unsieging) {}
      else if (siege) {
        if (!near && !foe) tell(u)(body.unsiege())
        // What shoots is shot at by itself; between that, the building
        else if (
          near && !foe && prey.visible && body.getOrderTarget != prey.bwapiUnit &&
          u.pixelDistanceEdge(prey) < 32 * 12
        ) tell(u)(body.attack(prey.bwapiUnit))
      } else if (near) tell(u)(body.siege())
      else tell(u, 48)(if (!body.isAttackFrame) body.attack(post.bwapi))
    }
  }
}
