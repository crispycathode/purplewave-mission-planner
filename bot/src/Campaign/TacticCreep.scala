package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile}
import Micro.Actions.Action
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Tactics.Tactic
import bwapi.{Order => Doing, TechType, UnitType}
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** From "creep" in plans/<mission>.json: a line of dug-in Siege Tanks that goes forward from post to post, for an army
  * that is to be kept alive.
  *
  *   who     BWAPI unit type names of the army. It belongs to this order from the frame "start"
  *   muster  [x,y] where they collect; "army" of them with "tanks" Siege Tanks among them set out. Whoever comes later
  *           goes after them in tens
  *   posts   [{"guard": [x,y], "dig": [[x,y],...]},...] in order: the others go before to "guard", which should lie
  *           among the Tanks, then every second Tank, then the rest. They go on when no enemy who can hurt them has
  *           been near for "quiet" seconds (4)
  *   target  BWAPI unit type: at the last post the Tanks shell the nearest one and nothing else; a Comsat Station shows
  *           it
  *   back    with fewer than this share of those who set out they go home and wait for a third more (0.4)
  */
case class Creep(
    who: Set[String],
    muster: Tile,
    army: Int,
    tanks: Int,
    posts: Vector[(Tile, Vector[Tile])],
    target: Option[UnitType],
    back: Double,
    quiet: Int,
    start: Int
)
object Creep {
  var now: Option[Creep]     = None
  def read(plan: Json): Unit = now = Option(plan.at("creep")).filter(_.isObject).map(j =>
    Creep(
      j.at("who").asJsonList.asScala.map(_.asString).toSet,
      Goal.tiles(Json.array(j.at("muster"))).head,
      j.at("army").asInteger,
      j.at("tanks").asInteger,
      j.at("posts").asJsonList.asScala.map(p =>
        (Goal.tiles(Json.array(p.at("guard"))).head, Goal.tiles(p.at("dig")))
      ).toVector,
      Option(j.at("target")).map(t => UnitType.valueOf(t.asString)),
      Option(j.at("back")).map(_.asDouble.doubleValue).getOrElse(0.4),
      Option(j.at("quiet")).map(_.asInteger.intValue).getOrElse(4),
      Option(j.at("start")).map(_.asInteger.intValue).getOrElse(0)
    )
  )

  def takes(u: FriendlyUnitInfo): Boolean =
    now.exists(c => With.frame >= c.start && c.who.contains(u.unitClass.bwapiType.toString))
}

/** Carries out the blackboard's creep. */
class TacticCreep extends Tactic {
  private val front   = new mutable.HashSet[FriendlyUnitInfo]
  private val pits    = new mutable.HashMap[FriendlyUnitInfo, Int]
  private val told    = new mutable.HashMap[FriendlyUnitInfo, Int]
  private val passed  = new mutable.HashMap[FriendlyUnitInfo, Int]
  private var post    = 0
  private var since   = 0 // when this post was made the goal
  private var trouble = 0 // when somebody dangerous was last near
  private var most    = 0
  private var more    = 1.0
  private var swept   = -1000
  private var logged  = -1000

  private def all: Vector[FriendlyUnitInfo] =
    With.units.ours.filter(u => u.complete && !u.loaded && Creep.takes(u)).toVector.sortBy(_.id)

  override def units: Seq[FriendlyUnitInfo] = if (Campaign.active && Creep.now.isDefined) all else Seq.empty
  private def dug(u: FriendlyUnitInfo): Boolean = u.unitClass.bwapiType ==
    UnitType.Terran_Siege_Tank_Siege_Mode

  private def siege: Boolean                  = With.game.self.hasResearched(TechType.Tank_Siege_Mode)
  private def dangerous(e: UnitInfo): Boolean = e.visible && !e.flying && !e.invincible &&
    !e.unitClass.isWorker && (e.canAttackGround || e.unitClass.bwapiType == UnitType.Terran_Bunker)

  override def launch(): Unit = if (Campaign.active) Creep.now.filter(With.frame >= _.start).foreach(c => {
    front --= front.filterNot(_.alive).toVector
    val army = all
    if (army.nonEmpty) {
      val home = army.filterNot(front.contains)
      val fit  = home.filter(_.pixelDistanceCenter(c.muster.center) < 32 * 9)
      if (front.isEmpty) {
        if (fit.size >= c.army * more && fit.count(Bombard.isTank) >= c.tanks && siege) {
          front ++= fit
          post = 0
          since = With.frame
          most = fit.size
          passed.clear()
          pits.clear()
          With.logger.debug(f"CAMPAIGN creep: ${fit.size} set out with ${fit.count(Bombard.isTank)} Tanks")
        }
      } else if (fit.size >= 10) {
        front ++= fit
        fit.foreach(passed(_) = 0)
        most = Math.max(most, front.size)
        With.logger.debug(f"CAMPAIGN creep: ${fit.size} go after them")
      }
      if (front.nonEmpty && front.size < most * c.back && post < c.posts.size - 1) {
        With.logger.debug(f"CAMPAIGN creep: only ${front.size} of $most left at post $post, back home")
        front.clear()
        more = Math.min(2.0, more * 1.33)
      }

      val target = c.target.flatMap(t =>
        Maff.minBy(
          With.units.enemy.filter(e => e.alive && e.unitClass.bwapiType == t)
        )(_.pixelDistanceCenter(c.posts.last._2.head.center))
      )
      val line  = front.toVector.sortBy(_.id)
      val tanks = line.filter(Bombard.isTank)
      val last  = post == c.posts.size - 1
      // Whoever came later passes the posts one after the other
      line.foreach(u =>
        while (
          passed.getOrElse(u, 0) < post &&
          u.pixelDistanceCenter(c.posts(passed.getOrElse(u, 0))._1.center) < 32 * 6
        ) passed(u) = passed.getOrElse(u, 0) + 1
      )
      val here = line.filter(passed.getOrElse(_, 0) >= post)
      tanks.foreach(t =>
        pits.getOrElseUpdate(t, (Iterator.from(0).find(n => !pits.exists(p => p._1.alive && p._2 == n))).get)
      )
      def pit(u: FriendlyUnitInfo, p: Int): Pixel = c.posts(p)._2(pits(u) % c.posts(p)._2.size).center
      val placed                                  =
        tanks.filter(t => here.contains(t) && dug(t) && t.pixelDistanceCenter(pit(t, post)) < 32 * 4)
      if (
        line.exists(u =>
          With.units.enemy.exists(e => dangerous(e) && e.pixelDistanceEdge(u) < 32 * (if (dug(u)) 12 else 8))
        )
      ) trouble = With.frame
      if (
        !last && tanks.nonEmpty &&
        (4 * placed.size >= 3 * tanks.size && 4 * here.size >= 3 * line.size ||
          With.framesSince(since) > 24 * 45 &&
          2 * placed.size >=
          tanks.size /* Tanks dug in where the way is narrow stop the rest */ ) &&
        With.framesSince(Math.max(trouble, since)) > 24 * c.quiet
      ) {
        post += 1
        since = With.frame
        With.logger.debug(f"CAMPAIGN creep: on to post $post with ${line.size}, ${tanks.size} Tanks")
      }
      if (post == c.posts.size - 1) target.foreach(t =>
        if (!t.visible && placed.nonEmpty && With.framesSince(swept) > 220) With.units.ours.find(s =>
          s.complete && s.unitClass.bwapiType == UnitType.Terran_Comsat_Station && s.energy >= 50
        )
          .foreach(s => {
            swept = With.frame
            s.bwapiUnit.useTech(TechType.Scanner_Sweep, t.pixel.bwapi)
          })
      )
      if (With.framesSince(logged) >= 120) {
        logged = With.frame
        With.logger.debug(
          f"CAMPAIGN creep: post $post, ${line.size} in front, ${placed.size} of ${tanks.size} Tanks dug in, ${home.size} behind, quiet for ${With.framesSince(Math.max(trouble, since))}" +
            target.map(t => f", target ${t.hitPoints} ${if (t.visible) "seen" else "unseen"}").getOrElse("")
            + " | " + line.groupBy(_.unitClass.toString).map(g =>
              g._1 + " " + g._2.size + " " +
                g._2.map(u => f"${u.tile.x},${u.tile.y}:${u.hitPoints}").mkString(" ")
            ).mkString("; ")
            + " | foes " + With.units.enemy.filter(e =>
              e.visible && line.exists(_.pixelDistanceCenter(e) < 32 * 13)
            ).groupBy(_.unitClass.toString).map(g =>
              g._1 + " " + g._2.map(e => f"${e.tile.x},${e.tile.y}").mkString(" ")
            ).mkString("; ")
        )
      }

      val ahead = tanks.zipWithIndex.filter(_._2 % 2 == 0).map(_._1).toSet
      // The second half follows when the first stands, or after 20 seconds
      val stands = ahead.count(placed.contains) * 3 >= ahead.size * 2 || With.framesSince(since) > 24 * 20
      army.foreach(u =>
        u.intend(this).setCanFlee(false).setAction(
          if (!front.contains(u)) new Guard(c.muster.center, 14)
          else if (
            passed.getOrElse(u, 0) < post &&
            !(Bombard.isTank(u) && dug(u) && passed.getOrElse(u, 0) == post - 1)
          ) new Guard(c.posts(passed.getOrElse(u, 0))._1.center, 6)
          else if (!Bombard.isTank(u)) new Guard(c.posts(post)._1.center, 5)
          else if (!ahead(u) && !stands && post > 0) new Dig(pit(u, post - 1), None)
          else new Dig(pit(u, post), if (last) target else None)
        )
      )
    }
  })

  private def tell(u: FriendlyUnitInfo, every: Int)(f: => Unit): Unit =
    if (With.framesSince(told.getOrElse(u, -1000)) >= every) { told(u) = With.frame; f }

  /** Fights whoever comes within so many tiles of the place, and otherwise goes there or stands. Marines who go out
    * farther to meet the enemy die under the shells of their own Tanks.
    */
  private class Guard(to: Pixel, reach: Int) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = {
      val body = u.bwapiUnit
      if (dug(u)) tell(u, 24)(body.unsiege())
      else {
        val foe = Maff.minBy(With.units.enemy.filter(e =>
          e.visible && !e.invincible && !e.unitClass.isWorker &&
            (e.canAttackGround || e.flying && u.canAttackAir ||
              e.unitClass.bwapiType == UnitType.Terran_Bunker) &&
            (if (e.flying) u.canAttackAir else u.canAttackGround) &&
            (e.pixelDistanceCenter(to) < 32 * reach ||
              e.pixelDistanceEdge(u) < 32 * 4 && u.pixelDistanceCenter(to) < 32 * reach)
        ))(_.pixelDistanceEdge(u))
        if (foe.isDefined) {
          if (body.getOrderTarget != foe.get.bwapiUnit && !body.isAttackFrame)
            tell(u, 16)(body.attack(foe.get.bwapiUnit))
        } else if (u.pixelDistanceCenter(to) > 32 * 3) {
          if (!body.isAttackFrame && (body.isIdle || body.getTargetPosition.getDistance(to.bwapi) > 32))
            tell(u, 36)(body.attack(to.bwapi))
        }
      }
    }
  }

  private class Dig(to: Pixel, target: Option[UnitInfo]) extends Action {
    override protected def perform(u: FriendlyUnitInfo): Unit = {
      val body  = u.bwapiUnit
      val there = u.pixelDistanceCenter(to) < 48 || u.pixelDistanceCenter(to) < 32 * 4 && body.isStuck
      if (body.getOrder == Doing.Sieging || body.getOrder == Doing.Unsieging) {}
      else if (dug(u)) {
        if (u.pixelDistanceCenter(to) > 32 * 4) tell(u, 24)(body.unsiege())
        else target.orElse(Maff.minBy(With.units.enemy.filter(b =>
          b.visible && b.unitClass.bwapiType == UnitType.Terran_Bunker && u.pixelDistanceEdge(b) < 32 * 12
        ))(_.pixelDistanceEdge(u))).filter(t =>
          t.visible && (body.isIdle || target.isDefined) && body.getOrderTarget != t.bwapiUnit
        ).foreach(t => tell(u, 8)(body.attack(t.bwapiUnit)))
      } else if (
        there || With.units.enemy.exists(e =>
          dangerous(e) && e.pixelDistanceEdge(u) < 32 * 11 && e.pixelDistanceEdge(u) > 32 * 4
        ) && target.isEmpty
      ) tell(u, 12)(body.siege())
      else if (body.getOrder != Doing.Move || body.getTargetPosition.getDistance(to.bwapi) > 16)
        tell(u, 12)(body.move(to.bwapi))
    }
  }
}
