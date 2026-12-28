package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Pixel, Tile}
import Micro.Actions.Action
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import Tactic.Tactics.Tactic
import bwapi.{Order => Doing, UnitType}
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** One stage of a raid: walk there together, then kill the target.
  *
  * @param target the id of a unit type
  * @param near   where the target stands
  * @param box    where the witness has to stand when the target dies, or it comes back
  * @param gather places on the route where all wait for all
  */
case class RaidLeg(route: Vector[Tile], target: Int, near: Tile, box: Vector[Int], gather: Set[Tile])

/** A small party walks to one target after another and fights nothing on the way, under a cloaking Arbiter if it has
  * one. From "raids" in plans/<mission>.json, a list; each sets out when the one before is over:
  *
  *   who      BWAPI unit type names; those present when the witness joins go
  *   witness  BWAPI unit type name
  *   legs     [{"route": [[x,y],...], "target": unit id, "near": [x,y], "box": [x0,y0,x1,y1]},...] in tiles. Optional
  *            "gather": [[x,y],...], places on the route where all wait for all; after the last one they charge
  *   army     how many fighters we must have before it sets out (0: as soon as the witness is ours)
  *   hide     where the witness waits afterwards, out of sight, for the next raid. That one walks without him,
  *            and he comes, by way of the tile "via", when the target is down to "call" health (1200)
  *   apart    [[x,y]] for a first raid only: the witness is already hiding there
  *   gap      how far ahead of the hindmost anyone may walk, in pixels (96)
  */
case class Raid(
    who: Set[String],
    witness: String,
    legs: Vector[RaidLeg],
    gap: Int,
    army: Int = 0,
    hide: Option[Tile] = None,
    via: Option[Tile] = None,
    apart: Option[Tile] = None,
    call: Int = 1200
) {

  /** Whether this unit is of a kind that goes on the raid. */
  def names(unit: FriendlyUnitInfo): Boolean =
    who.contains(unit.unitClass.bwapiType.toString) || witnesses(unit)

  def witnesses(unit: FriendlyUnitInfo): Boolean = unit.unitClass.bwapiType.toString == witness
}

/** Which raid is on, and who is on it. */
object Raid {
  def read(plan: Json): Vector[Raid] =
    Option(plan.at("raids")).map(_.asJsonList.asScala.map(one).toVector).getOrElse(Vector.empty)

  private def one(json: Json): Raid = Raid(
    who = json.at("who").asJsonList.asScala.map(_.asString).toSet,
    witness = json.at("witness").asString,
    legs = json.at("legs").asJsonList.asScala.map(leg).toVector,
    gap = Option(json.at("gap")).map(_.asInteger.intValue).getOrElse(96),
    army = Option(json.at("army")).map(_.asInteger.intValue).getOrElse(0),
    hide = Goal.tiles(json.at("hide")).headOption,
    via = Goal.tiles(json.at("via")).headOption,
    apart = Goal.tiles(json.at("apart")).headOption,
    call = Option(json.at("call")).map(_.asInteger.intValue).getOrElse(1200)
  )

  private def leg(json: Json): RaidLeg = RaidLeg(
    Goal.tiles(json.at("route")),
    json.at("target").asInteger,
    Tile(json.at("near").at(0).asInteger, json.at("near").at(1).asInteger),
    json.at("box").asJsonList.asScala.map(_.asInteger.intValue).toVector,
    Goal.tiles(json.at("gather")).toSet
  )

  /** Who is on it, chosen once, so that units made later stay with the army. */
  private val members = new mutable.HashSet[FriendlyUnitInfo]
  private var chosen  = false

  /** The number of the raid that is on, in the plan's list. */
  var index = 0

  /** Where the witness is hiding between raids. */
  var hidden: Option[Tile] = None

  /** The places where the target died for good. */
  val won = new mutable.HashSet[Vector[Int]]

  def reset(): Unit = {
    members.clear()
    chosen = false
    index = 0
    hidden = None
    won.clear()
  }

  /** This raid is over. Only a witness who hides stays with the next one. */
  def finish(raid: Raid): Unit = {
    index += 1
    chosen = false
    hidden = raid.hide
    members --= members.filterNot(unit => raid.witnesses(unit) && hidden.isDefined)
  }

  /** The same raid once more, with other people. */
  def again(): Unit = chosen = false

  def party: Vector[FriendlyUnitInfo] = members.filter(_.alive).toVector.sortBy(_.id)

  def takes(unit: FriendlyUnitInfo): Boolean = members.contains(unit)

  /** Chooses who goes, once there are enough of us.
    *
    * @param army how many fighters we have
    */
  def update(raids: Vector[Raid], army: Int): Unit = raids.lift(index).foreach(raid => {
    if (With.frame < 24 && raid.apart.isDefined) {
      hidden = raid.apart
      members ++= With.units.ours.filter(raid.witnesses)
    }
    if (!chosen && army >= raid.army && With.units.ours.exists(raid.witnesses)) {
      chosen = true
      members ++= With.units.ours.filter(unit => unit.complete && raid.names(unit))
      With.logger.debug("CAMPAIGN raid: " + party.map(_.unitClass).mkString(", "))
    }
  })
}

/** Carries out the blackboard's raid. Its units are kept out of squads by MissionPlanner.keepOut. */
class TacticRaid extends Tactic {

  /** Which leg of the raid we are on, and which place of its route we go to next. */
  private var leg  = 0
  private var step = 0

  /** When the target was first seen to be gone, or -1. */
  private var goneAt = -1
  private var told   = -1000

  /** Since when we wait at a gathering place, or -1. */
  private var gatherAt = -1

  /** Whether the hidden witness has been called. */
  private var coming = false

  /** Heroes who were hurt and have left the fight. */
  private val retired = new mutable.HashSet[FriendlyUnitInfo]

  override def units: Seq[FriendlyUnitInfo] =
    if (With.blackboard.raid().isEmpty) Seq.empty else Raid.party

  override def launch(): Unit = With.blackboard.raid().foreach(raid => {
    val away = Raid.party.filterNot(unit => raid.witnesses(unit) && Raid.hidden.isDefined)
    if (away.nonEmpty) act(raid, raid.legs(leg))
    else Raid.party.foreach(_.intend(this).setAction(new Lurk(Raid.hidden.get.center)))
    // All dead: gather another
    if (away.isEmpty && Raid.hidden.isDefined && step + leg > 0) {
      step = 0
      leg = 0
      coming = false
      Raid.again()
    }
  })

  private def inside(unit: UnitInfo, box: Vector[Int]): Boolean = (
    unit.tile.x >= box(0)
      && unit.tile.x < box(2)
      && unit.tile.y >= box(1)
      && unit.tile.y < box(3)
  )

  private def act(raid: Raid, now: RaidLeg): Unit = {
    val party = Raid.party
    val apart = Raid.hidden.isDefined
    // A hero who has to live but is not needed for the kill leaves while he can
    retired ++= party.filter(unit =>
      unit.unitClass.isHero && !raid.witnesses(unit) && unit.hitPoints + unit.shieldPoints < 270
    )
    val ground = party.filterNot(unit =>
      unit.flying || retired.contains(unit) || apart && raid.witnesses(unit)
    )
    val witness = party.find(raid.witnesses)
    val target  = With.units.enemy.find(enemy =>
      enemy.unitClass.id == now.target
        && enemy.alive
        && enemy.visible
        && enemy.pixelDistanceCenter(now.near.center) < 32 * 6
    )
    val center = Maff.centroid((if (ground.isEmpty) party else ground).map(_.pixel))
    if (With.framesSince(told) > 48) {
      told = With.frame
      logProgress(party, target, center)
    }
    followRoute(now, ground)

    // Dead, and still dead when the script has looked: on to the next
    if (now.near.visible && target.isEmpty && center.pixelDistance(now.near.center) < 32 * 8) {
      if (goneAt < 0) {
        goneAt = With.frame
        val seen = witness.exists(inside(_, now.box))
        With.logger.debug(f"CAMPAIGN raid: target $leg is dead, witness inside: $seen")
      }
      if (With.framesSince(goneAt) > 34) {
        leg += 1
        step = 0
        goneAt = -1
        if (witness.isDefined) Raid.won += now.box
        if (leg >= raid.legs.size) {
          leg = 0
          Raid.finish(raid)
        }
        return
      }
    } else goneAt = -1

    // From the last gathering place they charge: no more waiting for each other
    val charge = (
      step > now.route.lastIndexWhere(now.gather.contains)
        && (now.gather.nonEmpty || step >= now.route.size - 1)
    )
    val striking = charge && target.isDefined

    /** How far this unit still has to walk. */
    def left(unit: FriendlyUnitInfo): Double =
      if (step >= now.route.size) unit.pixelDistanceCenter(now.near.center)
      else {
        val rest = now.route.drop(step).map(_.center).sliding(2)
          .map(pair => if (pair.size > 1) pair(0).pixelDistance(pair(1)) else 0.0)
        unit.pixelDistanceCenter(now.route(step).center) + rest.sum
      }

    // One straggler does not stop everybody
    val stragglers = ground.size / (if (ground.size >= 10) 3 else 5)
    val hindmost   = Maff.max(ground.map(left).sorted.dropRight(stragglers)).getOrElse(0.0)

    /** People we cannot lose keep behind the third of the others. */
    def shielded(unit: FriendlyUnitInfo): Boolean = {
      val others = ground.filterNot(_.unitClass.isHero).map(left).sorted
      others.size < 3 || left(unit) > others(2) + 48
    }

    // With enough others, the witness comes in only for the end
    val many = ground.size >= 10
    val to   = now.route.lift(step).getOrElse(now.near).center
    if (apart && target.exists(_.hitPoints < raid.call)) coming = true
    val nearly =
      target.exists(_.hitPoints < (if (many) 350 else 250)) && !witness.exists(inside(_, now.box))

    def retreat: Action = {
      val first = raid.legs.head
      new Go(first.route.find(first.gather.contains).getOrElse(first.route.head).center)
    }

    /** The target is gone, and we wait to see whether it comes back. */
    def waitThere(unit: FriendlyUnitInfo): Action =
      if (!raid.witnesses(unit)) pest(unit).map(new Hit(_)).getOrElse(new Stay)
      else if (raid.hide.isEmpty && inside(unit, now.box)) new Stay
      else new Go(raid.hide.map(tile => corner(now.box, tile.center)).getOrElse(now.near.center))

    def action(unit: FriendlyUnitInfo): Action = {
      val isWitness = raid.witnesses(unit)
      if (retired.contains(unit)) retreat
      else if (goneAt >= 0) waitThere(unit)
      else if (apart && isWitness && !coming) new Lurk(Raid.hidden.get.center)
      else if (
        apart && isWitness && raid.via.exists(via =>
          unit.pixelDistanceCenter(now.near.center) > via.center.pixelDistance(now.near.center) + 48
        )
      ) new Go(raid.via.get.center)
      else if (unit.flying)
        new Go(
          if (striking) witness.map(_.pixel).getOrElse(center) else roof(center.project(to, 32))
        )
      else if (striking && many && isWitness && target.get.hitPoints > 800)
        new Go(now.route(Math.max(0, now.route.size - 2)).center)
      else if (striking && nearly && !isWitness) new Stay
      else if (
        striking && (
          apart
            || unit.pixelDistanceEdge(target.get) < 64
            || !unit.unitClass.isHero
            || shielded(unit)
        )
      ) new Hit(target.get)
      else if (apart && isWitness) new Go(now.near.center)
      else if (unit.unitClass.isHero && !shielded(unit)) new Stay
      // A big party stops to kill whoever hangs on to it, or it loses half its people on the way
      else if (many && !charge && unit.pixelDistanceCenter(center) < 32 * 9 && chaser(unit).isDefined)
        new Hit(chaser(unit).get)
      else if (!charge && left(unit) < hindmost - raid.gap) new Stay
      else new Go(to)
    }
    party.foreach(unit => unit.intend(this).setAction(action(unit)))
  }

  /** Moves `step` on. Together: whoever is ahead waits for the rest. At a gathering place everybody does, for six
    * seconds at most.
    */
  private def followRoute(now: RaidLeg, ground: Vector[FriendlyUnitInfo]): Unit = {
    var on = true
    while (on && step < now.route.size) {
      val here = ground.count(_.pixelDistanceCenter(now.route(step).center) < 32 * 4)
      if (here * 2 < ground.size) on = false
      else if (
        now.gather.contains(now.route(step)) && here < ground.size && {
          if (gatherAt < 0) gatherAt = With.frame
          With.framesSince(gatherAt) < 24 * 6
        }
      ) on = false
      else {
        step += 1
        gatherAt = -1
      }
    }
  }

  private def logProgress(
      party: Vector[FriendlyUnitInfo],
      target: Option[UnitInfo],
      center: Pixel
  ): Unit = {
    val who = party.map(unit =>
      f"${unit.unitClass} ${unit.tile} ${unit.hitPoints}+${unit.shieldPoints}"
    )
    val near = With.units.enemy
      .filter(enemy => enemy.visible && enemy.pixelDistanceCenter(center) < 32 * 10)
      .groupBy(_.unitClass.toString)
      .map { case (name, enemies) => name + " " + enemies.size }
    With.logger.debug(
      f"CAMPAIGN raid leg $leg step $step at ${center.tile}: " + who.mkString("; ") +
        target.map(enemy => f" | target ${enemy.hitPoints}").getOrElse("") +
        " | near " + near.mkString(", ")
    )
  }

  /** The part of the box nearest to where he is going next. */
  private def corner(box: Vector[Int], to: Pixel): Pixel = Pixel(
    Maff.clamp(to.x, 32 * box(0) + 20, 32 * box(2) - 20),
    Maff.clamp(to.y, 32 * box(1) + 20, 32 * box(3) - 20)
  )

  /** Whoever comes to bite us while we strike. The witness, who strikes hardest, leaves them to the others. */
  private def pest(unit: FriendlyUnitInfo): Option[UnitInfo] = Maff.minBy(With.units.enemy.filter(enemy =>
    enemy.alive
      && enemy.visible
      && !enemy.flying
      && !enemy.unitClass.isBuilding
      && enemy.canAttack
      && !enemy.burrowed
      && enemy.unitClass.maxHitPoints < 200
      && enemy.pixelDistanceCenter(unit) < 100
  ))(enemy => enemy.pixelDistanceCenter(unit) + enemy.hitPoints)

  /** The nearest enemy who hangs on to the party. */
  private def chaser(unit: FriendlyUnitInfo): Option[UnitInfo] = Maff.minBy(With.units.enemy.filter(enemy =>
    enemy.alive
      && enemy.visible
      && !enemy.burrowed
      && !enemy.unitClass.isBuilding
      && enemy.canAttack
      && !enemy.unitClass.isWorker
      && (if (enemy.flying) unit.canAttackAir else unit.canAttackGround)
      && enemy.pixelDistanceCenter(unit) < 32 * 7
  ))(_.pixelDistanceCenter(unit))

  /** Where to hover over the party: near enough to cloak it, in reach of as few guns as can be. */
  private def roof(over: Pixel): Pixel = {
    val guns = With.units.enemy
      .filter(enemy =>
        enemy.alive
          && enemy.unitClass.bwapiType == UnitType.Zerg_Spore_Colony
          && enemy.pixelDistanceCenter(over) < 32 * 14
      )
      .toVector
    val around = for (radius <- Seq(56.0, 104.0); i <- 0 until 12)
      yield Pixel(
        (over.x + radius * Math.cos(i * Math.PI / 6)).toInt,
        (over.y + radius * Math.sin(i * Math.PI / 6)).toInt
      )
    (over +: around).minBy(pixel =>
      (
        guns.map(gun => Math.max(0.0, 276 - gun.pixelDistanceCenter(pixel))).sum,
        pixel.pixelDistance(over)
      )
    )
  }

  /** Walk there, whatever happens. */
  private class Go(to: Pixel) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit = go(unit)

    def go(unit: FriendlyUnitInfo): Unit = {
      val body = unit.bwapiUnit
      if (
        unit.pixelDistanceCenter(to) > 12 && (
          body.getOrder != Doing.Move
            || body.getTargetPosition.getDistance(to.bwapi) > 40
            || body.isStuck
        )
      ) body.move(to.bwapi)
    }
  }

  /** Wait there. Slipping away from every detector that passes would bring the witness into sight of more of them. */
  private class Lurk(at: Pixel) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit = {
      if (With.framesSince(told) > 240) {
        told = With.frame
        With.logger.debug(
          f"CAMPAIGN raid: witness hides at ${unit.tile} ${unit.hitPoints}+${unit.shieldPoints}"
        )
      }
      new Go(at).go(unit)
    }
  }

  /** Stand still and shoot at what comes into range. */
  private class Stay extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (unit.bwapiUnit.getOrder != Doing.HoldPosition) unit.bwapiUnit.holdPosition()
  }

  /** Attack this one, whatever happens. */
  private class Hit(target: UnitInfo) extends Action {
    override protected def perform(unit: FriendlyUnitInfo): Unit =
      if (unit.bwapiUnit.getOrderTarget != target.bwapiUnit || unit.bwapiUnit.isIdle)
        unit.bwapiUnit.attack(target.bwapiUnit)
  }
}
