package Campaign

import Lifecycle.With
import bwapi.{Order, Position, TechType, UnitType, Unit => BUnit}
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** Plan option "careful": the runners and one storm caster go along the "route" a waypoint at a time.
  *
  * The caster storms what shows itself, and also what the map buried ("marks": x, y, unit, health) before anybody
  * walks there. A mark with health 0 lies off the way and is left alone. Hallucinated runners go ahead to set off
  * Infested Terrans, the runners strike only what comes close, and with nobody near all rest until shields and energy
  * are full. Distances are in pixels, times in frames.
  *
  * With "templar" the caster is a High Templar, whichever has the energy; another follows as his "reserve", and so do
  * the heroes. Then buildings that shoot, see the hidden or let more of them in are struck too, and whoever only flies
  * is ignored.
  */
class Careful(plan: Json) {
  private type Point = (Int, Int)
  private case class Mark(at: Point, kind: Int, health: Double)

  private val options                                       = plan.at("careful")
  private def option(name: String, default: Double): Double =
    Option(options.at(name)).map(_.asDouble).getOrElse(default)

  private def pair(json: Json): Point = (json.at(0).asInteger.intValue, json.at(1).asInteger.intValue)

  /** The middle of a tile, in pixels. */
  private def middle(tile: Point): Point = (tile._1 * 32 + 16, tile._2 * 32 + 16)

  private val kinds = plan.at("runners").asJsonList.asScala.map(_.asString).toSet
  private val way   = plan.at("route").asJsonList.asScala.map(pair).map(middle).toVector

  /** Waypoints that somebody must stand on exactly, because a console there opens a door. */
  private val touch = plan.at("touch").asJsonList.asScala.map(pair).map(middle).toSet
  private val marks = plan
    .at("marks")
    .asJsonList
    .asScala
    .map(mark =>
      Mark((mark.at(0).asInteger, mark.at(1).asInteger), mark.at(2).asInteger, mark.at(3).asDouble)
    )
    .toVector

  private val Bomb = UnitType.Zerg_Infested_Terran
  private val end  = way.size - 1

  /** At "hold" somebody goes to the "bait" and wakes the enemy; the others receive them at the hold. */
  private val hold = Option(options.at("hold")).map(tile => way.indexOf(middle(pair(tile)))).getOrElse(-1)
  private val bait = Option(options.at("bait")).map(tile => way.lastIndexOf(middle(pair(tile)))).getOrElse(-1)

  /** The map's sleepers, once awake, all go for one of the places where we have armed men, picked by chance. With
    * "spread", the rescued friends stand far away in these places, and a Marine wakes the enemy. Once the enemy has
    * gone by ("gap" frames), the caster, the runners and the last Marines run for the end. Somebody else presses the
    * last console if he can.
    */
  private val spread = Option(options.at("spread"))
    .map(_.asJsonList.asScala.map(pair).map(middle).toVector)
    .getOrElse(Vector.empty)

  private val lastConsole = way.lastIndexWhere(touch.contains)

  /** Which place of "spread" each friend has, by unit. */
  private val places = new mutable.HashMap[Int, Int]

  /** Which waypoint each unit that runs for the end is going to. */
  private val dash     = new mutable.HashMap[Int, Int]
  private var spreadAt = -1
  private var pressed  = false
  private var tapAt    = 0

  private val templar = options.has("templar")
  private val Forts = Set(UnitType.Zerg_Sunken_Colony, UnitType.Zerg_Spore_Colony, UnitType.Zerg_Nydus_Canal)
  private var casterId = -1

  /** At the end of the way, or with nobody left to go along it: the rest of the bot takes over again. */
  var over = false

  /** True while our own orders are being given: the rest of the bot may command nothing. */
  var speaking = false

  /** The waypoint the party is going to. */
  private var leg = 0

  /** Storms now falling: when each was cast, and where. */
  private var storms = Vector.empty[(Int, Point)]

  /** The spell just ordered: when, with how much energy, and where. A hallucination has a negative place. */
  private var pending: Option[(Int, Int, Point)] = None

  /** The last order given to each unit: when, its target or place, and its kind. */
  private val given = new mutable.HashMap[Int, (Int, Int, Int, Char)]

  /** Marks that are dead or turned out to be empty. */
  private val gone    = new mutable.HashSet[Int]
  private val tries   = new mutable.HashMap[Int, Int]
  private var resting = false
  private var since   = 0
  private var said    = ""
  private var stood   = 0
  private var engaged = 0
  private var phase   = 0
  private var phaseAt = 0
  private var lure    = -1
  private var duds    = Vector.empty[Point]
  private var dudsLeg = 0

  /** When each enemy building that shoots was first struck. */
  private val fortAt   = new mutable.HashMap[Int, Int]
  private val previous = new mutable.HashMap[Int, Point]

  // The phases of waking the enemy from the hold
  private final val Asleep   = 0
  private final val LureOut  = 1
  private final val Awake    = 2
  private final val Received = 3

  private def dist(a: Point, b: Point): Double = Math.hypot(a._1 - b._1, a._2 - b._2)

  /** How far a point is from the straight line between two others. */
  private def distToLine(point: Point, from: Point, to: Point): Double = {
    val dx     = (to._1 - from._1).toDouble
    val dy     = (to._2 - from._2).toDouble
    val square = dx * dx + dy * dy
    val along  =
      if (square == 0) 0.0
      else Math.max(0.0, Math.min(1.0, ((point._1 - from._1) * dx + (point._2 - from._2) * dy) / square))
    dist(point, (from._1 + (dx * along).toInt, from._2 + (dy * along).toInt))
  }

  private def pos(unit: BUnit): Point     = (unit.getX, unit.getY)
  private def hp(unit: BUnit): Double     = unit.getHitPoints + unit.getShields
  private def waypoint(index: Int): Point = way(Math.max(0, Math.min(end, index)))

  /** Whether a point lies this near to the next few legs of the way. */
  private def nearWay(point: Point, reach: Double, ahead: Int): Boolean =
    (leg to Math.min(end, leg + ahead)).exists(k => distToLine(point, waypoint(k - 1), waypoint(k)) < reach)

  /** Give an order, unless the unit had the same one a moment ago: 'm' moves, 'a' attacks, 'p' holds position. */
  private def go(unit: BUnit, kind: Char, to: Point, target: BUnit = null): Unit = {
    val now  = With.frame
    val old  = given.getOrElse(unit.getID, (0, -999, 0, ' '))
    val same = old._4 == kind &&
      (if (kind == 'a') old._2 == target.getID else Math.abs(old._2 - to._1) + Math.abs(old._3 - to._2) < 8)
    if (same && now < old._1 + (if (kind == 'p') 9999 else if (kind == 'a') 40 else 24)) return
    given(unit.getID) = if (kind == 'a') (now, target.getID, 0, kind) else (now, to._1, to._2, kind)
    kind match {
      case 'm' => unit.move(new Position(to._1, to._2))
      case 'a' => unit.attack(target)
      case _   => unit.holdPosition()
    }
  }

  /** Log what we do and how everybody is, once for each new thing. */
  private def say(ours: Vector[BUnit], text: String): Unit = if (said != text) {
    said = text
    With.logger.debug(f"CAMPAIGN careful $leg: $text | " +
      ours
        .map(unit =>
          s"${if (unit.isHallucination) "false " else ""}${unit.getType} ${unit.getX / 32},${unit.getY / 32} " +
            s"${unit.getHitPoints}+${unit.getShields}"
        )
        .mkString("; "))
  }

  def onFrame(): Unit = if (With.frame % 4 == 0 && With.frame > 0) {
    speaking = true
    try step()
    finally speaking = false
  }

  private def step(): Unit = {
    val now  = With.frame
    val ours = With.game.self.getUnits.asScala
      .filter(u => !u.getType.isBuilding && u.getHitPoints > 0 && u.isCompleted && u.getType.canMove)
      .toVector
      .sortBy(_.getID)
    val casters = ours.filter(_.getType == UnitType.Protoss_High_Templar)
    if (templar && !casters.exists(u => u.getID == casterId && (u.getEnergy >= 75 || pending.isDefined)))
      casters.sortBy(-_.getEnergy).headOption.foreach(u =>
        if (u.getID != casterId) {
          casterId = u.getID
          pending = None
        }
      )
    val hero = if (templar) casters.find(_.getID == casterId)
    else ours.find(u => u.getType.isHero && u.getType.abilities.contains(TechType.Psionic_Storm))
    if (hero.isEmpty) {
      if (templar) {
        over = true
        say(ours, "no caster is left")
      }
      return
    }
    val caster  = hero.get
    val full    = option("hero", 280)
    val runners = ours.filter(u => u != caster && kinds.contains(u.getType.toString))
    val real    = runners.filterNot(_.isHallucination)
    val fakes   = runners.filter(_.isHallucination)
    val others  = if (templar) casters.filter(_ != caster) else Vector.empty
    if (templar) {
      if (real.isEmpty) {
        over = true
        say(ours, "nobody is left to go ahead")
        return
      }
      (others.map((_, 1)) ++ ours.filter(_.getType.isHero).map((_, 2))).foreach { case (u, back) =>
        val q = waypoint(leg - back)
        if (dist(pos(u), q) > 48) go(u, 'm', q) else go(u, 'p', pos(u))
      }
    }

    // Those who run for the end go on whatever happens
    if (dash.nonEmpty) {
      val pressers = ours.exists(u => u != caster && dash.contains(u.getID))
      ours
        .filter(u => dash.contains(u.getID))
        .foreach(u => {
          var next = dash(u.getID)
          if (pressed && next + 6 >= lastConsole && next < lastConsole + 5) next = lastConsole + 5
          var on = true
          while (
            on && next < end &&
            dist(pos(u), waypoint(next)) < (if (touch.contains(waypoint(next))) 24 else 72)
          ) {
            if (next == lastConsole && !pressed) {
              if (tapAt == 0) tapAt = now
              if (now - tapAt < 80) on = false
              else {
                pressed = true
                say(ours, "the last console is pressed")
              }
            }
            if (u == caster && pressers && !pressed && next + 6 >= lastConsole) on = false
            if (on) next += 1
          }
          dash(u.getID) = next
          go(u, 'm', waypoint(next))
        })
      if (now % 240 == 0)
        With.logger.debug(s"CAMPAIGN careful run ${ours
            .filter(u => dash.contains(u.getID))
            .map(u =>
              s"${u.getType} ${u.getX / 32},${u.getY / 32} ${u.getHitPoints}+${u.getShields} to ${dash(u.getID)}"
            )
            .mkString("; ")}")
      if (dash.contains(caster.getID)) return
    }

    // The friends go to their places, and stay there
    if (spreadAt >= 0) {
      val movers = ours.filter(u =>
        !u.isHallucination && u != caster && !kinds.contains(u.getType.toString)
          && u.getType != UnitType.Terran_Marine
      )
      movers.foreach(u => {
        val place = spread(places.getOrElseUpdate(u.getID, places.size) % spread.size)
        if (dist(pos(u), place) > 40) go(u, 'm', place)
      })
      if (
        phase == Asleep &&
        (now - spreadAt > 6000
          || movers.forall(u => dist(pos(u), spread(places(u.getID) % spread.size)) < 90))
      ) {
        phase = LureOut
        say(ours, "all in their places, the lure goes")
      }
    }

    val casterAt = pos(caster)
    val energy   = caster.getEnergy
    var foes     = With.game.enemies.asScala
      .flatMap(_.getUnits.asScala)
      .filter(e =>
        e.isVisible && !e.isBurrowed && e.getHitPoints > 0 && !e.isInvincible && e.getType.canMove
          && !e.getType.isBuilding && !marks.exists(m => m.health == 0 && dist(pos(e), m.at) < 80)
          && (if (templar) caster +: real else ours).exists(u =>
            dist(pos(u), pos(e)) < (if (u == caster) 320 else 224)
          )
          && !(templar && (e.isFlying || e.getType == UnitType.Zerg_Overlord))
      )
      .toVector
    // Who has done nothing for a long time does not know of us: go on as if he were not there
    if (foes.isEmpty || foes.exists(e => ours.exists(u => dist(pos(u), pos(e)) < option("close", 150))))
      engaged = now
    if (now - engaged > 480) {
      foes = Vector.empty
      if (now - engaged > 960) engaged = now
    }
    // Where they will be when the storm falls
    val soon = foes
      .map(e => {
        val at     = pos(e)
        val before = previous.getOrElse(e.getID, at)
        val lead   = option("aim", 18) / 4
        (e.getID, (at._1 + ((at._1 - before._1) * lead).toInt, at._2 + ((at._2 - before._2) * lead).toInt))
      })
      .toMap
    previous.clear()
    foes.foreach(e => previous(e.getID) = pos(e))

    // What the map buried, and is still there as far as we know
    marks.indices
      .filterNot(gone.contains)
      .foreach(k => {
        val at = marks(k).at
        if (
          ours.exists(u => !u.isHallucination && dist(pos(u), at) < 60)
          || storms.exists(s => now - s._1 > 70 && dist(s._2, at) < 56)
        ) gone += k
      })
    storms = storms.filter(now - _._1 < 80)
    val hidden = marks.indices
      .filter(k =>
        marks(k).health > 0 && !gone.contains(k) && !storms.exists(s => dist(s._2, marks(k).at) < 56)
      )
      .map(k => (marks(k).at, marks(k).health * (if (marks(k).kind == Bomb.id) 3 else 1)))

    def stormy(at: Point, radius: Double): Boolean =
      storms.exists(s => dist(s._2, at) < radius) || pending.exists(s => dist(s._3, at) < radius)
    def cast(at: Point): Unit = {
      pending = Some((now, energy, at))
      given.remove(caster.getID)
      caster.useTech(TechType.Psionic_Storm, new Position(at._1, at._2))
    }

    // What a storm would do to them, less what it would do to us
    val reach                    = if (phase == LureOut || phase == Awake) 288 else option("reach", 340)
    def worth(at: Point): Double =
      (foes
        .filter(e => dist(soon(e.getID), at) < 52 && !stormy(soon(e.getID), 48))
        .map(e => Math.min(100, hp(e)) * (if (e.getType == Bomb) 3 else 1))
        .sum
        - ours
          .filter(u => !u.isHallucination && dist(pos(u), at) < 66)
          .map(u =>
            if (u == caster && phase > Asleep && caster.getShields > 130) option("ownt", 0.3) * 100
            else option("own", 2) * Math.min(100, hp(u))
          )
          .sum)
    // A storm can fall on each of them, or half way between two
    val spots = foes.map(e => soon(e.getID)) ++
      (for (
        a <- foes;
        b <- foes if a.getID < b.getID;
        first  = soon(a.getID);
        second = soon(b.getID) if dist(first, second) < 96
      ) yield ((first._1 + second._1) / 2, (first._2 + second._2) / 2))

    // The energy tells whether the spell we ordered was cast. If not, that spot is no good for now
    pending.foreach { case (at, had, spot) =>
      if (energy < had - 40) {
        if (spot._1 >= 0) storms :+= ((now, spot))
        pending = None
      } else if (
        now - at >
          (if (caster.getOrder == Order.CastPsionicStorm || caster.getOrder == Order.CastHallucination) 300
           else 40)
      ) {
        pending = None
        if (dudsLeg != leg) {
          duds = Vector.empty
          dudsLeg = leg
        }
        if (spot._1 >= 0) duds :+= spot
      }
    }
    if (dudsLeg != leg) {
      duds = Vector.empty
      dudsLeg = leg
    }

    val receiving = phase == LureOut || phase == Awake
    val health    = foes.map(hp).sum
    val usual     =
      if (receiving) option("horde", 300) else if (health > 400) option("crowd", 200) else option("worth", 80)
    // From the big fight on there is nothing to save for: storm whatever is left, bombs first, and never stand about
    // full of energy
    val least =
      if (
        real.isEmpty && energy >= 150 && health <= option("few", 90)
        || phase > Asleep && energy >= 200 && now - since > 2000
      ) 15
      else if (phase == Asleep) usual
      else Math.max(
        15,
        Math.min(
          if (foes.exists(_.getType == Bomb)) option("bomb", 100) else usual,
          option("part", 0.4) * health
        )
      )
    val good =
      if (spots.isEmpty || energy < 75) None
      else Some(spots.map(spot => (worth(spot), spot)).maxBy(_._1))
        .filter(best => !duds.exists(dud => dist(dud, best._2) < 100) && best._1 >= least)
    val casting = pending.isDefined
    var busy    = casting
    good.filter(best => !casting && dist(casterAt, best._2) < reach).foreach { case (value, spot) =>
      say(ours, f"storm ${spot._1 / 32},${spot._2 / 32} worth $value%.0f energy $energy")
      cast(spot)
      busy = true
    }

    // Those who lie buried where the map put them
    val ahead: Option[(Double, Point)] =
      if (foes.nonEmpty || casting || energy < 75) None
      else {
        def buriedWorth(at: Point): Double = hidden.filter(m => dist(m._1, at) < 50).map(_._2).sum -
          200.0 * ours.count(u => !u.isHallucination && dist(pos(u), at) < 70)
        val candidates = hidden
          .filter(m => nearWay(m._1, option("sweep", 260), 1))
          .map(m =>
            hidden
              .filter(other => dist(other._1, m._1) < 96)
              .map(other => ((other._1._1 + m._1._1) / 2, (other._1._2 + m._1._2) / 2))
              .map(spot => (buriedWorth(spot), spot))
              .maxBy(_._1)
          )
          .filter(c => c._1 >= option("buried", 30) && !duds.exists(dud => dist(dud, c._2) < 100))
        if (candidates.isEmpty) None else Some(candidates.maxBy(c => c._1 - 0.5 * dist(c._2, casterAt)))
      }
    val bombMarks =
      marks.indices.filter(k => marks(k).kind == Bomb.id && marks(k).health > 0 && !gone.contains(k))
    ahead
      .filter(best =>
        !(option("decoys", 1) > 0 && real.nonEmpty && bombMarks.exists(k => dist(marks(k).at, best._2) < 60))
          && !busy && dist(casterAt, best._2) < reach
      )
      .foreach { case (value, spot) =>
        say(ours, f"storm the buried ${spot._1 / 32},${spot._2 / 32} worth $value%.0f energy $energy")
        cast(spot)
        busy = true
      }

    // False runners go and set off the bombs
    val bombs = bombMarks.filter(k => nearWay(marks(k).at, option("bombs", 260), option("scout", 3).toInt))
    val bomb  = if (bombs.isEmpty) None else Some(bombs.minBy(k => dist(marks(k).at, casterAt)))
    bomb.foreach(k =>
      if (fakes.exists(u => dist(pos(u), marks(k).at) < 48) && !foes.exists(_.getType == Bomb)) gone += k
    )
    val waiting = option("decoys", 1) > 0 && bomb.isDefined && real.nonEmpty
    if (waiting && fakes.isEmpty && foes.isEmpty && !busy && energy >= option("spare", 245)) {
      val model = real.maxBy(_.getShields)
      if (dist(casterAt, pos(model)) < 300) {
        say(ours, s"hallucination, energy $energy")
        tries(bomb.get) = tries.getOrElse(bomb.get, 0) + 1
        if (tries(bomb.get) > option("tries", 3)) gone += bomb.get
        pending = Some((now, energy, (-999, -999)))
        given.remove(caster.getID)
        caster.useTech(TechType.Hallucination, model)
        busy = true
      }
    }
    bomb.foreach(k => fakes.foreach(go(_, 'm', marks(k).at)))
    val steady = runners.filterNot(u => u.isHallucination && bomb.isDefined)

    val few     = option("few", 90)
    val closing =
      foes.filter(e => ours.exists(u => !u.isHallucination && dist(pos(u), pos(e)) < option("close", 150)))
    val total = foes.map(hp).sum
    if (now % 2400 == 0)
      With.logger.debug(
        s"CAMPAIGN careful $leg state: caster ${casterAt._1 / 32},${casterAt._2 / 32} ${caster.getOrder} " +
          s"energy $energy foes ${foes.size} resting $resting bomb ${bomb.map(marks(_).at)} " +
          s"ahead $ahead pending $pending"
      )
    def most(u: BUnit): Double = if (templar) u.getType.maxShields else 60

    // Nobody is there: rest, wake the enemy from the hold, or go on
    if (foes.isEmpty) {
      // Nobody rests in reach of a Sunken Colony, and nobody behind it is safe
      val fort = if (templar && leg > 1) With.game.enemies.asScala
        .flatMap(_.getUnits.asScala)
        .filter(e =>
          e.isVisible && Forts.contains(e.getType) && e.getHitPoints > 0 && !e.isInvincible &&
            (dist(pos(e), waypoint(leg)) < 330 || real.exists(u => dist(pos(u), pos(e)) < 240))
        )
        .toVector
        .sortBy(e => dist(pos(e), pos(real.head)))
        .headOption
      else None
      if (fort.exists(e => fortAt.getOrElseUpdate(e.getID, now) > now - 1500)) {
        since = now
        say(ours, s"strike the ${fort.get.getType} at ${fort.get.getX / 32},${fort.get.getY / 32}")
        real.foreach(go(_, 'a', casterAt, fort.get))
        if (!busy) go(caster, 'p', casterAt)
        return
      }
      if (templar && leg == end && real.exists(u => dist(pos(u), waypoint(end)) < 160) && !resting) {
        over = true
        say(ours, "the way is clear")
        return
      }
      if (
        real.exists(u => u.getShields < most(u) * option("weary", 0.8)) ||
        energy < option("low", 200) && fakes.isEmpty
      )
        resting = true
      def whole = real.forall(u => u.getShields >= most(u) * option("shields", 0.95)) &&
        (caster +: others).forall(_.getEnergy >= option("energy", 245)) &&
        caster.getShields >= full
      if (whole) resting = false
      if (hold >= 0 && bait >= 0 && leg == hold && phase < Received) {
        since = now
        if (spread.nonEmpty) {
          val friends = ours
            .filter(u => u != caster && !kinds.contains(u.getType.toString))
            .sortBy(u => (if (u.getType == UnitType.Terran_Marine) 0 else 1, u.getID))
          if (
            spreadAt < 0 && whole && (caster +: real).forall(u => dist(pos(u), waypoint(hold)) < 200)
            && (friends.nonEmpty || dist(casterAt, waypoint(hold)) < 24)
          ) {
            lure = (friends ++ real).headOption.map(_.getID).getOrElse(-1)
            spreadAt = now
            say(ours, "the friends spread out")
          }
          if (phase == Awake && now - phaseAt > option("gap", 350)) {
            ours
              .filter(u => !u.isHallucination && !places.contains(u.getID))
              .foreach(u => dash(u.getID) = hold + 1)
            say(ours, "the others run")
            return
          }
        } else if (
          phase == Asleep && whole && (caster +: real).forall(u => dist(pos(u), waypoint(hold)) < 200)
        ) {
          val friends = ours
            .filter(u => u != caster && !kinds.contains(u.getType.toString))
            .sortBy(u => (if (u.getType == UnitType.Terran_Marine) 0 else 1, u.getID)) ++ real
          if (friends.isEmpty) phase = Received
          else {
            lure = friends.head.getID
            phase = LureOut
            say(ours, "the lure goes")
          }
        }
        if (phase == LureOut)
          ours.find(_.getID == lure).filter(u => dist(pos(u), waypoint(bait)) > 30) match {
            case Some(u) => go(u, 'm', waypoint(bait))
            case None    =>
              phase = Awake
              phaseAt = now
              say(ours, "they are awake")
          }
        if (phase == Awake && now - phaseAt > option("receive", 2500) && whole) {
          phase = Received
          say(ours, "all received")
        }
        if (phase > Asleep || spreadAt >= 0) {
          resting = true
          real.filter(u => dist(pos(u), waypoint(hold)) > 100).foreach(go(_, 'm', waypoint(hold)))
          if (!busy && dist(casterAt, waypoint(hold)) > 24) go(caster, 'm', waypoint(hold))
          return
        }
      }
      if (resting || waiting) {
        since = now
        say(ours, "rest")
      } else {
        if (touch.contains(waypoint(leg))) since = Math.max(since, now - 1500)
        val slack   = if (now - since > 480) 240 else 80
        val arrived =
          if (touch.contains(waypoint(leg))) (caster +: runners).exists(u => dist(pos(u), waypoint(leg)) < 24)
          else (caster +: real).forall(u => dist(pos(u), waypoint(leg)) < slack)
        // The map looks at its consoles only every 31 frames
        if (!touch.contains(waypoint(leg)) || !arrived) stood = now
        if (
          arrived && (!touch.contains(waypoint(leg)) || now - stood > option("press", 80)) && leg < end
          && storms.isEmpty && ahead.forall(best => dist(best._2, casterAt) >= reach)
        ) {
          leg += 1
          since = now
        }
      }
      // Stand off while the false ones work. Two at a time do not fit through some doors: they step back in turn.
      val stuck      = now - since > 900 && (now - since) % 600 < 200
      val casterTurn = (now - since) / 600                % 2 == 0
      val back       = option("standoff", 2).toInt
      if (waiting && fakes.nonEmpty && back > 0 || stuck) {
        (if (busy) real else caster +: real).foreach(u =>
          if (stuck && (u == caster) == casterTurn) go(u, 'm', waypoint(leg))
          else if (dist(pos(u), waypoint(leg - Math.max(1, back))) > 60)
            go(u, 'm', waypoint(leg - Math.max(1, back)))
        )
        return
      }
      steady.foreach(u =>
        if (resting) go(u, 'p', pos(u))
        else if (dist(pos(u), waypoint(leg)) > (if (touch.contains(waypoint(leg)) || leg == end) 8 else 40))
          go(u, 'm', waypoint(leg))
      )
      if (!busy) {
        if (resting) go(caster, 'p', casterAt)
        else if (dist(casterAt, waypoint(leg)) > 12) go(caster, 'm', waypoint(leg))
      }
      return
    }

    // Somebody is there: the runners first. More of them come out of a Nydus Canal while we rest, so a party that is
    // stronger goes on fighting when the storms are spent
    val strong = templar && real.map(hp).sum >= option("strong", 1.5) * total
    val fight  = closing.nonEmpty || total <= few || strong
    steady.foreach(u => {
      val at   = pos(u)
      val prey = foes.filter(e => {
        val away = dist(pos(e), at)
        (away < 40 || !stormy(pos(e), 80)) &&
        (away < option("lunge", 128) || total <= few || strong) &&
        (dist(pos(e), casterAt) < option("leash", 320) || strong && dist(pos(e), waypoint(leg)) < 400)
      })
      if (stormy(at, 70)) {
        val storm = (storms.map(_._2) ++ pending.map(_._3)).minBy(dist(_, at))
        go(u, 'm', if (dist(storm, casterAt) > 60) casterAt else waypoint(leg - 1))
      } else if (fight && prey.nonEmpty)
        go(u, 'a', at, prey.minBy(e => dist(pos(e), at) + 0.5 * dist(pos(e), casterAt)))
      else { // Between the caster and them
        val nearest = pos(foes.minBy(e => dist(pos(e), casterAt)))
        val away    = Math.max(1.0, dist(nearest, casterAt))
        val part    = Math.min(option("guard", 40), away / 2) / away
        val to      = (
          casterAt._1 + ((nearest._1 - casterAt._1) * part).toInt,
          casterAt._2 + ((nearest._2 - casterAt._2) * part).toInt
        )
        if (dist(at, to) > 48) go(u, 'm', to) else go(u, 'p', at)
      }
    })

    // Then the caster
    val bombNear = foes
      .filter(e => e.getType == Bomb)
      .map(e => dist(pos(e), casterAt))
      .reduceOption(_ min _)
      .getOrElse(9999.0)
    if (
      (real.nonEmpty || phase > Asleep) &&
      (energy < 75 && bombNear < option("flee", 230) || bombNear < 130 && option("flee", 230) > 0)
    ) {
      pending = None
      go(caster, 'm', waypoint(leg - 2))
      return
    }
    if (busy) return
    if (strong && !foes.exists(e => dist(pos(e), casterAt) < 100)) {
      if (good.isDefined) go(caster, 'm', good.get._2)
      else if (dist(casterAt, waypoint(leg - 1)) > 60) go(caster, 'm', waypoint(leg - 1))
      else go(caster, 'p', casterAt)
    } else if (receiving) {
      if (dist(casterAt, waypoint(leg)) > 60) go(caster, 'm', waypoint(leg)) else go(caster, 'p', casterAt)
    } else if (good.isDefined) go(caster, 'm', good.get._2)
    else if (foes.exists(e => dist(pos(e), casterAt) < 160) || energy < 75 && total > few) {
      // Away from them, back along the way
      val safe = (0 to leg).reverse.find(k => foes.forall(e => dist(pos(e), waypoint(k)) > 330)).getOrElse(0)
      if (closing.isEmpty) say(ours, s"back to $safe, energy $energy")
      val nearest = (safe to leg).minBy(k => dist(casterAt, waypoint(k)))
      if (closing.isEmpty && dist(casterAt, waypoint(safe)) < 80) leg = Math.max(1, safe)
      go(caster, 'm', waypoint(if (nearest > safe) nearest - 1 else safe))
    } else if (closing.nonEmpty || total > few) go(caster, 'p', casterAt)
  }
}
