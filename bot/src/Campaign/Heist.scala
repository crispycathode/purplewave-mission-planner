package Campaign

import Lifecycle.With
import bwapi.{Position, TechType, UnitType, Unit => BUnit}
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** Plan option "heist", for a mission of several stages without a base, in each of which a new party is set down and
  * Civilians have to reach beacons (XTerran02).
  *
  * {"stages": [{"near": [x, y], "steps": [step, ...]}, ...]}. The stage is the one whose "near" is closest to where new
  * people of ours appear. Its steps are done one after another; places are tiles:
  *
  *   {"go": [[x, y], ...]} The armed men fight their way along it, the others a place behind them. Without armed men
  *       all walk together.
  *   {"flare": [x, y], "kind"} A Medic blinds the enemy unit nearest to there (of that BWAPI type).
  *   {"lock": [x, y], "kind"} A Ghost puts it under Lockdown.
  *   {"locks": [[[x, y], [x, y]], ...]} As many Ghosts as pairs: each hides at the second place, then all at once stop
  *       what is at the first. With more places in a pair, for a Tank on a cliff that only shows when it fires: once
  *       all are hidden, a Medic walks along them to be shot at, one after another, and each Ghost acts as soon as he
  *       sees his Tank.
  *   {"nuke": [x, y]} A Ghost calls a missile down there. Without a missile, and with none on the way, this is passed
  *       over.
  *   {"pilot": [x, y], "by": [[x, y], ...]} One Civilian walks to the beacon there, the next if he dies. "all": true
  *       sends all of them.
  *   {"pilots": [{"to": [x, y], "by": [...]}, ...]} All these at once, each the next time from the start if his man
  *       dies.
  *   {"rest": energy} Until every Ghost has that much.
  *
  * A beacon that is gone has been used. A step that takes longer than "seconds" (90, for a place on the way 60) is
  * given up. In the last battle all Battlecruisers keep together, and each begins with the Yamato Gun.
  */
class Heist(json: Json) {
  private type P = (Int, Int)
  private case class Step(
      kind: String,
      at: Vector[P],
      by: Vector[P],
      unit: Option[String],
      seconds: Int,
      all: Boolean,
      jobs: Vector[Vector[P]] = Vector.empty
  )

  private case class Stage(near: P, steps: Vector[Step])
  private def spot(j: Json): P          = (j.at(0).asInteger * 32 + 16, j.at(1).asInteger * 32 + 16)
  private def spots(j: Json): Vector[P] = if (j == null) Vector.empty
  else if (j.at(0).isArray) j.asJsonList.asScala.map(spot).toVector else Vector(spot(j))
  private val stages = json.at("stages").asJsonList.asScala.map(s =>
    Stage(
      spot(s.at("near")),
      s.at("steps").asJsonList.asScala.map(j => {
        val kind = Vector("go", "flare", "locks", "lock", "nuke", "pilots", "pilot", "rest").find(j.has).get
        val jobs = kind match {
          case "locks"  => j.at(kind).asJsonList.asScala.map(spots).toVector
          case "pilots" =>
            j.at(kind).asJsonList.asScala.map(q => spots(q.at("by")) :+ spot(q.at("to"))).toVector
          case _ => Vector.empty
        }
        Step(
          kind,
          if (jobs.nonEmpty) jobs.map(q => if (kind == "locks") q.head else q.last)
          else if (kind == "rest") Vector((j.at(kind).asInteger.intValue, 0)) else spots(j.at(kind)),
          spots(j.at("by")),
          Option(j.at("kind")).map(_.asString),
          Option(j.at("seconds")).map(_.asInteger.intValue).getOrElse(if (kind == "go") 60 else 90),
          j.has("all"),
          jobs
        )
      }).toVector
    )
  ).toVector

  private val gather = spot(json.at("gather"))

  /** True while our own orders are being given: the rest of the bot may command nothing. */
  var speaking               = false
  private var stage          = -1
  private var step           = 0
  private var leg            = 0
  private var began          = 0
  private var alone          = true
  private var post: P        = (0, 0)
  private var behind: P      = (0, 0)
  private var pilot          = -1
  private var pilotAt: P     = (0, 0)
  private var pilotLeg       = 0
  private var stolen         = 0
  private var cast           = -10000
  private var caster         = -1
  private val taken          = new mutable.HashMap[Int, Int] // Job of this step, and who has it
  private val legs           = new mutable.HashMap[Int, Int]
  private val lures          = new mutable.HashMap[Int, Int]
  private val lastAt         = new mutable.HashMap[Int, P]
  private var fired          = -1
  private val stood, stopped = new mutable.HashSet[Int]
  private val given          = new mutable.HashMap[Int, (Int, String, P)]
  private val yamato = new mutable.HashMap[Int, Int] // Target, and when the last shot at it was ordered
  private val shots  = new mutable.HashMap[Int, Int]
  private val health = new mutable.HashMap[Int, Int]

  private def pos(u: BUnit): P         = (u.getX, u.getY)
  private def dist(a: P, b: P): Double = Math.hypot(a._1 - b._1, a._2 - b._2)
  private def say(s: String): Unit     = With.logger.debug(f"CAMPAIGN heist ${stage + 1}.${step + 1}: $s")
  private def tile(p: P)               = f"(${p._1 / 32},${p._2 / 32})"
  private def order(u: BUnit, kind: String, to: P, again: Int = 48): Unit = {
    val old = given.getOrElse(u.getID, (-1000, "", (0, 0)))
    if (
      old._2 == kind && dist(old._3, to) < 16 &&
      (With.framesSince(old._1) < again || kind == "storm" && !u.isIdle && With.framesSince(old._1) < 240)
    ) return
    if (u.isAttackFrame && old._2 == kind) return
    given(u.getID) = (With.frame, kind, to)
    val at = new Position(to._1, to._2)
    kind match {
      case "storm" => if (!u.attack(at)) u.move(at)
      case "heal"  => if (!u.useTech(TechType.Healing, at) && !u.attack(at)) u.move(at)
      case _       => u.move(at)
    }
  }

  private def tend(u: BUnit, to: P, kind: String, near: Int = 72): Unit =
    if (dist(pos(u), to) > near) order(u, kind, to)

  def onFrame(): Unit = if (With.frame % 4 == 0 && With.frame > 0) {
    speaking = true
    try act()
    finally speaking = false
  }

  private def foes: Vector[BUnit] = With.game.enemies.asScala.flatMap(_.getUnits.asScala).filter(e =>
    e.isVisible && e.getHitPoints > 0 && !e.isInvincible
  ).toVector

  private def armed(e: BUnit): Boolean = e.getType.canAttack || e.getType == UnitType.Terran_Bunker
  private def next(why: String): Unit  = {
    say(f"done after ${With.framesSince(began)} frames: $why")
    step += 1
    leg = 0
    began = With.frame
    pilot = -1
    caster = -1
    taken.clear()
    legs.clear()
    lures.clear()
    lastAt.clear()
    fired = -1
    stood.clear()
    stopped.clear()
  }

  private def beacon(at: P): Boolean =
    With.game.getAllUnits.asScala.exists(b => b.getType.toString.contains("Beacon") && dist(pos(b), at) < 72)

  private def silos: Vector[BUnit] =
    With.game.self.getUnits.asScala.filter(_.getType == UnitType.Terran_Nuclear_Silo).toVector

  private def act(): Unit = {
    val ours = With.game.self.getUnits.asScala.filter(u =>
      !u.getType.isBuilding && u.getHitPoints > 0 && u.isCompleted && u.getType.canMove
    ).toVector.sortBy(_.getID)
    val fleet = ours.filter(_.getType == UnitType.Terran_Battlecruiser)
    if (fleet.nonEmpty) { battle(fleet); return }
    if (ours.isEmpty) { alone = true; return }
    // A pilot sent after the last beacon was used is still there when the next party lands: four of ours together tell
    val landed =
      stages.indices.find(i => i > stage && ours.count(u => dist(stages(i).near, pos(u)) < 32 * 14) >= 4)
    if (alone || landed.isDefined) {
      alone = false
      val s = landed.getOrElse(stages.indices.minBy(i => dist(stages(i).near, pos(ours.head))))
      if (s != stage) {
        stage = s
        step = 0
        leg = 0
        began = With.frame
        pilot = -1
        caster = -1
        post = pos(ours.head)
        behind = post
        cast = -10000
        say("set down: " +
          ours.map(u => f"${u.getType} ${tile(pos(u))} energy ${u.getEnergy}").mkString(", "))
      }
    }
    ours.foreach(u => {
      if (health.get(u.getID).exists(_ > u.getHitPoints + 9))
        say(f"${u.getType} ${tile(pos(u))} hurt, ${health(u.getID)} to ${u.getHitPoints}")
      health(u.getID) = u.getHitPoints
    })
    health.keys.filterNot(k => ours.exists(_.getID == k)).toVector.foreach(k => {
      health.remove(k)
      given.remove(k)
      say(f"lost or gone: unit $k")
    })
    val men = ours.filter(u =>
      u.getType.canAttack && u.getType != UnitType.Terran_Ghost && u.getType != UnitType.Terran_Civilian
    )
    val ghosts = ours.filter(_.getType == UnitType.Terran_Ghost)
    val medics = ours.filter(_.getType == UnitType.Terran_Medic)
    val pilots = ours.filter(_.getType == UnitType.Terran_Civilian)
    val seen   = foes
    val now    = stages(stage).steps.lift(step)
    if (With.frame % 1200 == 0 && silos.nonEmpty) say("silos: " + silos.map(b =>
      f"${b.hasNuke} training ${b.isTraining} ${b.getRemainingTrainTime} ${b.getTrainingQueue}"
    ).mkString("; "))
    if (With.frame % 240 == 0) say(
      f"${now.map(s => s.kind + " " + s.at.map(tile).mkString(" ")).getOrElse("nothing left")}, leg $leg | " +
        ours.groupBy(_.getType.toString).map(g =>
          g._1 + " " + g._2.map(u => f"${tile(pos(u))} ${u.getHitPoints}/${u.getEnergy}").mkString(" ")
        ).mkString("; ") + " | foes " +
        seen.groupBy(_.getType.toString).map(g => g._1 + " " + g._2.size).mkString(", ")
    )
    now match {
      case Some(s) => s.kind match {
          case "go"     => go(s, men, ours, seen)
          case "pilot"  => fly(s, pilots)
          case "pilots" => flyAll(s, pilots)
          case "locks"  => locks(s, ghosts, medics, seen)
          case "rest"   =>
            if (ghosts.forall(_.getEnergy >= s.at.head._1) || With.framesSince(began) > 24 * s.seconds)
              next("rested")
          case _ => spell(s, ghosts, medics, seen)
        }
      case None =>
    }
    // Who has nothing better to do. The step may just have changed: judged by the old one, Ghosts would come out of
    // hiding
    val after = stages(stage).steps.lift(step)
    men.foreach(u => {
      if (
        u.getType == UnitType.Terran_Marine && !u.isStimmed && u.getHitPoints > 25 &&
        seen.exists(e => armed(e) && dist(pos(e), pos(u)) < 32 * 7)
      ) u.useTech(TechType.Stim_Packs)
      tend(u, post, "storm", 96)
    })
    medics.filter(u => u.getID != caster && !lures.values.exists(_ == u.getID)).foreach(tend(
      _,
      if (men.isEmpty) post else center(men),
      "heal",
      48
    ))
    ghosts.filter(u => u.getID != caster && !taken.values.exists(_ == u.getID)).foreach(u => {
      // After a Lockdown they stay in hiding: on the way back, in the open, the Tanks shoot them
      if (after.exists(_.kind == "pilots") && u.isCloaked) {
        if (u.isMoving && With.frame % 24 == 0) u.stop()
      } else {
        tend(u, behind, "move")
        if (u.isCloaked && !seen.exists(e => armed(e) && dist(pos(e), pos(u)) < 32 * 15)) u.decloak()
      }
    })
    pilots.filter(u =>
      u.getID != pilot && !taken.values.exists(_ == u.getID) &&
        !(after.exists(s => s.kind == "pilot" && s.all))
    ).foreach(tend(_, behind, "move"))
  }

  private def center(us: Vector[BUnit]): P = (us.map(_.getX).sum / us.size, us.map(_.getY).sum / us.size)

  private def go(s: Step, men: Vector[BUnit], ours: Vector[BUnit], seen: Vector[BUnit]): Unit = {
    val lead = if (men.nonEmpty) men else ours
    val to   = s.at(leg)
    post = to
    behind = if (men.isEmpty) to else if (leg > 0) s.at(leg - 1) else behind
    val there = lead.count(u => dist(pos(u), to) < 32 * 4)
    val quiet = men.isEmpty ||
      !seen.exists(e => armed(e) && !e.isFlying && lead.exists(u => dist(pos(u), pos(e)) < 32 * 9))
    val late = With.framesSince(began) > 24 * s.seconds
    if (3 * there >= 2 * lead.size && quiet || late) {
      if (late) say(f"late at ${tile(to)}, $there of ${lead.size} there, quiet $quiet")
      leg += 1
      began = With.frame
      if (leg >= s.at.size) { next(f"at ${tile(to)}"); behind = to }
    }
  }

  /** Those who are wanted for a beacon. One who vanished beside it has done his work. */
  private def fly(s: Step, pilots: Vector[BUnit]): Unit = {
    val beacon = s.at.head
    if (s.all) {
      pilots.foreach(order(_, "move", beacon))
      if (With.framesSince(began) > 24 * s.seconds) next("sent them all")
      return
    }
    pilots.find(_.getID == pilot) match {
      case Some(u) =>
        pilotAt = pos(u)
        while (pilotLeg < s.by.size && dist(pilotAt, s.by(pilotLeg)) < 80) pilotLeg += 1
        order(u, "move", s.by.lift(pilotLeg).getOrElse(beacon), 24)
      case None =>
        if (pilot >= 0) {
          if (dist(pilotAt, beacon) < 112) {
            stolen += 1
            next(f"a Battlecruiser is ours, $stolen in all")
            return
          }
          say(f"pilot $pilot was lost at ${tile(pilotAt)}")
          pilot = -1
        }
        if (pilots.nonEmpty) {
          val u = pilots.minBy(p => (-p.getHitPoints / 10, dist(pos(p), beacon)))
          pilot = u.getID
          pilotAt = pos(u)
          pilotLeg = 0
          say(f"pilot $pilot makes for ${tile(beacon)}")
        } else if (With.framesSince(began) > 24 * s.seconds) next("no pilot")
    }
  }

  private def flyAll(s: Step, pilots: Vector[BUnit]): Unit = {
    s.jobs.indices.foreach(i =>
      taken.get(i).foreach(id =>
        pilots.find(_.getID == id) match {
          case Some(u) => lastAt(i) = pos(u)
          case None    =>
            if (lastAt.get(i).exists(dist(_, s.at(i)) < 112)) {
              stolen += 1
              say(f"a Battlecruiser is ours, $stolen in all")
            } else say(f"pilot $id was lost at ${lastAt.get(i).map(tile)}")
            taken.remove(i)
            lastAt.remove(i)
        }
      )
    )
    val left = s.jobs.indices.filter(i => beacon(s.at(i)))
    if (left.isEmpty) { next("all beacons are used"); return }
    if (With.framesSince(began) > 24 * s.seconds) {
      if (step == stages(stage).steps.size - 1) began =
        With.frame // Nothing comes after it but the next platform, and that only when no pilot is left
      else { next(f"${left.size} beacons are left"); return }
    }
    left.foreach(i =>
      pilots.find(p => taken.get(i).contains(p.getID)) match {
        case Some(u) =>
          val way = s.jobs(i)
          while (legs(i) < way.size - 1 && dist(pos(u), way(legs(i))) < 80) legs(i) += 1
          order(u, "move", way(legs(i)), 24)
        case None => pilots.filterNot(p => taken.values.exists(_ == p.getID)).sortBy(p =>
            dist(pos(p), s.at(i))
          ).headOption.foreach(u => {
            taken(i) = u.getID
            legs(i) = 0
            say(f"pilot ${u.getID} makes for ${tile(s.at(i))}")
          })
      }
    )
  }

  private def locks(s: Step, ghosts: Vector[BUnit], medics: Vector[BUnit], seen: Vector[BUnit]): Unit = {
    if (With.framesSince(began) > 24 * s.seconds) { next("given up"); return }
    def prey(i: Int) = seen.filter(e =>
      !e.isFlying && !e.getType.isBuilding && dist(pos(e), s.at(i)) < 72
    ).sortBy(e => dist(pos(e), s.at(i))).headOption
    s.jobs.indices.foreach(i =>
      if (!ghosts.exists(g => taken.get(i).contains(g.getID))) {
        taken.remove(i)
        if (!prey(i).exists(_.isLockedDown)) ghosts.filter(g =>
          g.getEnergy >= 100 && !taken.values.exists(_ == g.getID)
        ).sortBy(g => dist(pos(g), s.jobs(i)(1))).headOption.foreach(g => taken(i) = g.getID)
      }
    )
    s.jobs.indices.foreach(i => if (prey(i).exists(_.isLockedDown)) stopped += i)
    s.jobs.indices.foreach(i =>
      if (
        ghosts.exists(g =>
          taken.get(i).contains(g.getID) &&
            (dist(pos(g), s.jobs(i)(1)) < 56 ||
              dist(pos(g), s.jobs(i)(1)) < 144 &&
              !g.isMoving && With.framesSince(given.get(g.getID).map(_._1).getOrElse(With.frame)) > 24)
        )
      ) stood += i
    )
    val luring = s.jobs.exists(_.size > 2)
    val ready  = s.jobs.indices.forall(i => !taken.contains(i) || (prey(i).isDefined || luring) && stood(i))
    if (fired < 0 && (ready || With.framesSince(began) > 24 * s.seconds * 2 / 3)) {
      fired = With.frame
      say(f"now, ready $ready, ${taken.size} Ghosts for ${s.jobs.size}")
    }
    s.jobs.indices.foreach(i =>
      ghosts.find(g => taken.get(i).contains(g.getID)).foreach(g => {
        if (!g.isCloaked && g.getEnergy >= 130) g.cloak()
        // A Tank on higher ground is not seen from the place eight tiles off: go nearer until it is
        else if (!stood(i)) tend(g, s.jobs(i)(1), "move", 24)
        else if (prey(i).isEmpty) { if (!stopped(i) && !luring) order(g, "move", s.at(i), 24) }
        else if (fired < 0) {
          if (With.framesSince(given.get(g.getID).map(_._1).getOrElse(-1000)) > 24) {
            given(g.getID) = (With.frame, "stop", pos(g))
            g.stop()
          }
        } else if (prey(i).exists(_.isLockedDown)) {}
        else if (
          With.framesSince(given.get(g.getID).filter(_._2 == "lock").map(_._1).getOrElse(-1000)) > 36
        ) {
          given(g.getID) = (With.frame, "lock", pos(g))
          val ok = g.useTech(TechType.Lockdown, prey(i).get)
          say(
            f"Ghost ${tile(pos(g))} energy ${g.getEnergy} locks ${prey(i).get.getType} ${tile(pos(prey(i).get))}: $ok"
          )
        }
      })
    )
    if (fired > 0 && With.framesSince(fired) > 12) {
      val open = s.jobs.indices.filterNot(stopped)
      open.headOption.filter(_ => luring).foreach(i =>
        medics.find(m => lures.get(i).contains(m.getID)) match {
          case Some(m) =>
            val way = s.jobs(i).drop(2)
            while (legs.getOrElse(i, 0) < way.size - 1 && dist(pos(m), way(legs.getOrElse(i, 0))) < 80)
              legs(i) = legs.getOrElse(i, 0) + 1
            order(m, "move", way(legs.getOrElse(i, 0)), 24)
          case None => medics.filterNot(m => lures.values.exists(_ == m.getID)).sortBy(m =>
              dist(pos(m), s.jobs(i).last)
            ).headOption.foreach(m => {
              lures(i) = m.getID
              legs(i) = 0
              say(f"Medic ${m.getID} draws the fire of ${tile(s.at(i))}")
            })
        }
      )
      if (open.isEmpty || With.framesSince(fired) > 24 * (if (luring) 45 else 12))
        next(f"${s.jobs.size - open.size} of ${s.jobs.size} are stopped")
    }
  }

  private def spell(s: Step, ghosts: Vector[BUnit], medics: Vector[BUnit], seen: Vector[BUnit]): Unit = {
    val at                  = s.at.head
    val (who, tech, energy) = s.kind match {
      case "flare" => (medics, TechType.Optical_Flare, 75)
      case "lock"  => (ghosts, TechType.Lockdown, 100)
      case _       => (ghosts, TechType.Nuclear_Strike, 0)
    }
    if (With.framesSince(began) > 24 * s.seconds) { next("given up"); return }
    if (s.kind == "nuke" && cast < began && !silos.exists(b => b.hasNuke || b.isTraining)) {
      next("no missile")
      return
    }
    if (s.kind == "nuke" && cast < began && !silos.exists(_.hasNuke)) return
    val prey = seen.filter(e =>
      s.unit.forall(_ == e.getType.toString) && dist(pos(e), at) < 32 * 5
    ).sortBy(e => dist(pos(e), at)).headOption
    if (s.kind == "lock" && prey.exists(_.isLockedDown)) { next("it is locked"); return }
    if (s.kind == "flare" && prey.exists(_.isBlind)) { next("it is blind"); return }
    // The missile falls some fifteen seconds after the call; its caller must live until then
    if (
      s.kind == "nuke" && cast > began && With.framesSince(cast) > 24 * 6 &&
      !With.game.getNukeDots.asScala.exists(d => dist((d.getX, d.getY), at) < 96) &&
      !ghosts.exists(g => g.getID == caster && g.getOrder.toString.startsWith("Nuke"))
    ) { next("the missile has fallen, or its caller"); return }
    val able = who.filter(_.getEnergy >= energy)
    if (!who.exists(_.getID == caster)) {
      caster = -1
      able.sortBy(u => (-u.getEnergy / 25, dist(pos(u), at))).headOption.foreach(u => {
        caster = u.getID
        say(f"${u.getType} ${u.getID} energy ${u.getEnergy} goes to ${s.kind} at ${tile(at)}")
      })
    }
    who.find(_.getID == caster).foreach(u => {
      val away = dist(pos(u), at)
      val busy = u.getOrder.toString.startsWith("Nuke") || u.getOrder.toString.contains("Cast")
      if (u.getType == UnitType.Terran_Ghost && !u.isCloaked && u.getEnergy >= energy + 30 && away < 32 * 18)
        u.cloak()
      else if (!busy) {
        val reach = s.kind match {
          case "nuke" => 32 * 10
          case "lock" => 32 * 8
          case _      => 32 * 9
        }
        if (s.kind == "nuke") {
          if (away > reach + 24) order(u, "move", at, 24)
          else if (With.framesSince(cast) > 24) {
            val ok = u.useTech(tech, new Position(at._1, at._2))
            if (ok) cast = With.frame
            say(
              f"calls the missile down from ${tile(pos(u))}: $ok, missiles ${With.game.self.completedUnitCount(UnitType.Terran_Nuclear_Missile)}, cloaked ${u.isCloaked}"
            )
          }
        } else if (prey.exists(e => dist(pos(e), pos(u)) < reach + 64)) {
          if (With.framesSince(cast) > 16) {
            cast = With.frame
            say(
              f"casts from ${tile(pos(u))}: ${u.useTech(tech, prey.get)}, energy ${u.getEnergy}, cloaked ${u.isCloaked}"
            )
          }
        } else order(u, "move", at, 24)
      }
    })
  }

  private var fought                             = false
  private def battle(fleet: Vector[BUnit]): Unit = {
    val seen = foes.filter(_.getType == UnitType.Terran_Battlecruiser)
    if (With.frame % 120 == 0) With.logger.debug(f"CAMPAIGN heist fleet: " +
      fleet.map(u => f"${tile(pos(u))} ${u.getHitPoints}/${u.getEnergy}").mkString(" ") + " | against " +
      seen.map(u => f"${tile(pos(u))} ${u.getHitPoints}").mkString(" "))
    if (seen.nonEmpty && !fought) {
      fought = true
      With.logger.debug("CAMPAIGN heist: the fleets meet")
    }
    val yamatoHurt         = 250
    def due(e: BUnit): Int =
      if (yamato.get(e.getID).exists(With.framesSince(_) < 200)) shots.getOrElse(e.getID, 0) else 0
    val middle = center(fleet)
    val prime  = seen.sortBy(e => (e.getHitPoints / 100, dist(pos(e), middle))).headOption
    fleet.foreach(u => {
      val busy = u.getOrder.toString.contains("Yamato")
      if (!busy) {
        val mark = if (u.getEnergy < 150) None
        else seen.filter(e =>
          dist(pos(e), pos(u)) < 32 * 11 && e.getHitPoints > yamatoHurt * due(e) + 100
        ).sortBy(e => (-due(e), dist(pos(e), pos(u)))).headOption
        if (mark.isDefined && With.framesSince(given.get(u.getID).map(_._1).getOrElse(-1000)) > 12) {
          val e = mark.get
          given(u.getID) = (With.frame, "yamato", pos(e))
          if (u.useTech(TechType.Yamato_Gun, e)) {
            shots(e.getID) = due(e) + 1
            yamato(e.getID) = With.frame
          }
        } else if (mark.isEmpty) {
          val foe = seen.filter(e => dist(pos(e), pos(u)) < 32 * 8).sortBy(e =>
            (e.getHitPoints / 60, dist(pos(e), pos(u)))
          ).headOption
          if (foe.isDefined) {
            if (
              u.getOrderTarget != foe.get && !u.isAttackFrame &&
              With.framesSince(given.get(u.getID).map(_._1).getOrElse(-1000)) > 16
            ) { given(u.getID) = (With.frame, "attack", pos(foe.get)); u.attack(foe.get) }
          }
          // Nobody goes to them alone: together, where we wait, until they have come or there is nothing left to wait
          // for
          else if (dist(pos(u), gather) > 32 * 4) order(u, "move", gather)
          else if (fought && seen.isEmpty) order(u, "storm", gather)
          else if (
            prime.isDefined && fleet.count(v => dist(pos(v), gather) < 32 * 7) * 3 >= fleet.size * 2 &&
            With.framesSince(metSince) > 24 * 20
          ) order(u, "storm", pos(prime.get))
        }
      }
    })
  }

  /** When most of the fleet was first together with an enemy left to go to. */
  private var metAt         = -1
  private def metSince: Int = {
    if (metAt < 0) metAt = With.frame
    metAt
  }
}
