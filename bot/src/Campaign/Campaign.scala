package Campaign

import Lifecycle.With
import Mathematics.Maff
import Mathematics.Points.{Tile, TileRectangle}
import Performance.Repeatable
import ProxyBwapi.Races.Protoss
import ProxyBwapi.UnitClasses.{UnitClass, UnitClasses}
import ProxyBwapi.UnitInfo.{FriendlyUnitInfo, UnitInfo}
import bwapi._
import mjson.Json

import scala.collection.JavaConverters._
import scala.collection.mutable

/** Campaign mode: on when bwapi-data/AI/campaign.json exists, which tools/play.py writes. It names the mission, its
  * brief (tools/maps/brief.py), the plan if there is one, and the limits of this game.
  *
  * This object starts what plays the mission, enforces the limits, and writes the log that the tools read.
  */
object Campaign {
  var active: Boolean = false
  var mission: String = ""

  /** The game is being filmed for a video (play.py --film): the camera keeps its shots for longer. */
  var filmed: Boolean                  = false
  var limits: Limits                   = Limits.free
  var plan: Option[CampaignGameplan]   = None
  private var careful: Option[Careful] = None
  private var heist: Option[Heist]     = None

  /** "handover" in the plan: {"near": [x, y], "templar": N, "plan": {...}}. Once N High Templar are ours and somebody
    * of ours stands there, the careful plan leads the party. When it is over the mission planner has the command again.
    */
  private var handover: Option[Json] = None
  private def takeOver(): scala.Unit = {
    if (careful.exists(_.over)) {
      careful = None
      With.logger.debug("CAMPAIGN careful plan is over")
    }
    handover.filter(h =>
      With.frame % 24 == 0 &&
        With.units.ours.count(u => Protoss.HighTemplar(u)) >= h.at("templar").asInteger &&
        With.units.ours.exists(_.pixelDistanceCenter(Tile(
          h.at("near").at(0).asInteger,
          h.at("near").at(1).asInteger
        ).center) < 128)
    ).foreach(h => {
      handover = None
      careful = Some(new Careful(h.at("plan")))
      With.logger.debug("CAMPAIGN careful plan takes over")
    })
  }

  private var branch: Option[Branch] = None

  /** Ways that our own buildings must not narrow: "keepClear" in the plan, [[x1, y1, x2, y2], ...] in tiles. */
  var keepClear: Vector[TileRectangle] = Vector.empty

  def clearWays(plan: Json): scala.Unit = if (plan.has("keepClear"))
    keepClear = plan.at("keepClear").asJsonList.asScala
      .map(box =>
        TileRectangle(
          Tile(box.at(0).asInteger, box.at(1).asInteger),
          Tile(box.at(2).asInteger + 1, box.at(3).asInteger + 1)
        )
      )
      .toVector

  // How many commands were refused, sent, and begun by units themselves against a limit, by what they were
  private val refused    = new mutable.HashMap[String, Int]
  private val selfActing = new mutable.HashMap[String, Int]
  private val commanded  = new mutable.HashMap[String, Int]

  /** Whether this game is a mission, known before onStart. With no game loaded, as in tests, it is not. */
  def present: Boolean =
    Option(With.bwapiData).exists(_.readFromARWToString("campaign.json").isDefined)

  /** Where the map really has town halls. Its start markers only place the camera, tiles away from any base. Terrain
    * analysis needs this before onStart.
    */
  def mapHalls: Vector[Tile] = Option(With.bwapiData)
    .flatMap(_.readFromARWToString("campaign.json"))
    .map(text => Goal.tiles(Json.read(text).at("brief").at("halls")))
    .getOrElse(Vector.empty)

  /** The game numbers only the players that take part, the map all eight: the map's number of each of the
    * game's.
    */
  private var slots: Vector[Int] = Vector.empty

  def slot(id: Int): Int = slots.lift(id).getOrElse(id)

  /** Players, by the game's number, whom the mission wants destroyed though the game calls them neutral. */
  var foes: Set[Int] = Set.empty

  def readPlayers(): scala.Unit = {
    val json = With.bwapiData.readFromARWToString("campaign.json").map(Json.read)

    def ints(key: String): Vector[Int] = json
      .flatMap(j => Option(j.at(key)))
      .map(_.asJsonList.asScala.map(_.asInteger.intValue).toVector)
      .getOrElse(Vector.empty)

    slots = ints("slots")
    foes = ints("foes").map(slot => slots.indexOf(slot)).filter(_ >= 0).toSet
  }

  def onStart(): scala.Unit = {
    active = false
    plan = None
    careful = None
    heist = None
    handover = None
    branch = None
    limits = Limits.free
    keepClear = Vector.empty
    CommandGate.rule = null
    CommandGate.tape = null
    Raid.reset()
    Economy.reset(null)
    WayOut.reset()
    Seq(refused, selfActing, commanded).foreach(_.clear())
    made.clear()
    With.bwapiData.readFromARWToString("campaign.json").foreach(text => {
      active = true
      // Until the limits are read without error, no command at all may pass
      CommandGate.rule = new CommandGate.Rule {
        override def allows(unit: Unit, command: UnitCommand): Boolean = false
      }
      try begin(Json.read(text))
      catch { case e: Exception => With.logger.debug("CAMPAIGN ERROR, all commands blocked: " + e) }
    })
  }

  /** A tile the plan names under this key. */
  private def planTile(json: Json, key: String): Option[Mathematics.Points.Tile] = Option(json.at("plan"))
    .filter(plan => plan.isObject && plan.has(key))
    .map(plan => Mathematics.Points.Tile(plan.at(key).at(0).asInteger, plan.at(key).at(1).asInteger))

  /** Reads campaign.json and starts what it asks for. */
  private def begin(json: Json): scala.Unit = {
    mission = json.at("mission").asString
    filmed = json.has("film")
    // Without a plan file the bot makes its own (AutoPlan.scala), in this same object, so that branches can change
    // it too
    if (!json.has("plan") || !json.at("plan").isObject) json.set(
      "plan",
      AutoCareful.plan(json.at("brief")).getOrElse(Json.`object`("auto", true.asInstanceOf[AnyRef]))
    )
    Economy.reset(json.at("brief"))
    Jumps.read(json.at("brief"))
    readSpared(json.at("brief"))
    limits = Option(json.at("limits")).map(Limits.parse).getOrElse(Limits.free)
    plan = Some(new MissionPlanner(
      json.at("brief"),
      Option(json.at("plan")).filter(plan => plan.isObject && !plan.has("careful"))
    ))
    careful = Option(json.at("plan"))
      .filter(plan => plan.isObject && plan.has("careful"))
      .map(new Careful(_))
    heist = Option(json.at("plan"))
      .filter(plan => plan.isObject && plan.has("heist"))
      .map(plan => new Heist(plan.at("heist")))
    handover = Option(json.at("plan"))
      .filter(plan => plan.isObject && plan.has("handover"))
      .map(_.at("handover"))
    Option(json.at("plan")).filter(_.isObject).foreach(clearWays)
    Option(json.at("plan")).filter(_.isObject).foreach(plan => {
      Flight.read(plan)
      Bombard.read(plan)
      Creep.read(plan)
    })
    Economy.seize = planTile(json, "seize")
    Economy.first = planTile(json, "first")
    branch = Option(json.at("branches"))
      .map(new Branch(_, json.at("plan"), () => plan.foreach(_.planChanged())))
    CommandGate.rule = new CommandGate.Rule {
      override def allows(unit: Unit, command: UnitCommand): Boolean =
        careful.forall(_.speaking) && heist.forall(_.speaking) &&
          judge(unit, command, count = !Tape.playing)
    }
    With.configuration.camera = true
    // Drawing every frame costs as much time as the bot does
    Option(json.at("frameskip")).foreach(frames => {
      With.game.setLocalSpeed(json.at("speed").asInteger)
      With.game.setFrameSkip(frames.asInteger)
    })
    Tape.onStart(Option(json.at("tapeUntil")).map(_.asInteger.intValue).getOrElse(0))
    With.logger.debug(f"CAMPAIGN $mission limits: ${Option(json.at("limits"))}")
    val makeable = UnitClasses.all.filter(unit =>
      unit.bwapiType.getRace == With.game.self.getRace && !unit.isHero && canMake(unit)
    )
    With.logger.debug("CAMPAIGN can make: " + makeable.mkString(", "))
    showPlayers()
  }

  private var playersShown = ""

  /** Who is an enemy to the game, and to the bot. A mission's script may change alliances on the way, so this is
    * looked at again.
    */
  private def showPlayers(): scala.Unit = {
    def standing(player: Player): String =
      if (player == With.game.self) "us"
      else if (player.isNeutral) "neutral"
      else {
        val enemy  = player.isEnemy(With.game.self)
        val agreed = With.enemies.exists(_.bwapiPlayer == player) == enemy
        (if (enemy) "enemy" else "friend") + (if (agreed) "" else " (the bot thinks otherwise)")
      }

    val now = With.game.getPlayers.asScala
      .map(player =>
        s"${player.getID} ${player.getName} ${player.getRace} ${player.getType} " + standing(player)
      )
      .mkString("; ")
    if (now != playersShown) {
      playersShown = now
      With.logger.debug(f"CAMPAIGN players at ${With.frame}: $now")
    }
  }

  ////////////
  // Limits //
  ////////////

  /** For a tape: only when there are limits, as without them all of it may pass. */
  def judgeOfTapes: CommandGate.Rule =
    if (limits.any) new CommandGate.Rule {
      override def allows(unit: Unit, command: UnitCommand): Boolean = judge(unit, command, count = true)
    }
    else null

  /** Whether the limits let this command pass.
    *
    * @param count whether to count it for the report. While a tape plays, what the bot itself says is not sent, and so
    *              not counted.
    */
  private def judge(unit: Unit, command: UnitCommand, count: Boolean): Boolean = {
    val target  = command.getTarget
    val allowed = limits.allows(
      unit.getType,
      command.getType,
      command.getUnitType,
      if (target == null) UnitType.None else target.getType,
      target != null && target.getPlayer.isEnemy(With.game.self),
      command.getTechType
    )
    val made  = command.getUnitType
    val key   = f"${unit.getType} ${command.getType}" + (if (made == UnitType.None) "" else " " + made)
    val tally = if (allowed) commanded else refused
    if (count) tally(key) = tally.getOrElse(key, 0) + 1
    allowed
  }

  /** Whether the mission and the limits let us make this, including everything it requires, and use it once we have it.
    */
  def canMake(unit: UnitClass): Boolean =
    !active || limits.usable(unit.bwapiType) && canMake(unit.bwapiType, Set.empty)

  private def canMake(unit: UnitType, seen: Set[UnitType]): Boolean = (
    seen.contains(unit)
      || (With.game.self.isUnitAvailable(unit)
        && limits.build.allows(unit)
        && (unit.requiredTech == TechType.None
          || With.game.self.hasResearched(unit.requiredTech)
          || With.game.self.isResearchAvailable(unit.requiredTech))
        && unit.requiredUnits.keySet.toArray(Array.empty[UnitType]).forall(required =>
          With.units.existsOurs(UnitClasses.get(required)) || canMake(required, seen + unit)
        ))
  )

  /** Whether the mission lets us research this, and to what level. */
  def canResearch(tech: ProxyBwapi.Techs.Tech): Boolean = (
    !active
      || With.game.self.hasResearched(tech.bwapiTech)
      || With.game.self.isResearchAvailable(tech.bwapiTech)
  )

  def mostLevels(upgrade: ProxyBwapi.Upgrades.Upgrade): Int =
    if (active) With.game.self.getMaxUpgradeLevel(upgrade.bwapiType) else Int.MaxValue

  /** Players whose buildings must stand: the mission is lost with the first of them that falls. */
  private var spared: Set[Int] = Set.empty

  /** A sieged Tank shoots at whatever comes, and what lands beside it may be a building that must stand. */
  def besideSpared(at: Mathematics.Points.Pixel, pixels: Double): Boolean =
    sparedAt.exists(_.pixelDistance(at) < pixels)

  private var sparedAt: Vector[Mathematics.Points.Pixel] = Vector.empty

  /** What nobody may finish yet, with less health than this: the Overmind comes back to life without a Dark Templar
    * beside it.
    */
  var unfinished: Option[(ProxyBwapi.UnitInfo.UnitInfo, Int)] = None
  def spares(target: ProxyBwapi.UnitInfo.UnitInfo): Boolean   =
    unfinished.exists(u => u._1 == target && target.hitPoints < u._2) || fated(target)

  private def fated(target: ProxyBwapi.UnitInfo.UnitInfo): Boolean = spared.nonEmpty &&
    target.unitClass.isBuilding && !target.isOurs && spared.contains(slot(target.player.id))

  /** Which of them fell, and who of ours stood near: without this a lost mission does not tell why. */
  def onDestroy(unit: Unit): scala.Unit = if (spared.nonEmpty) With.units.get(unit).filter(fated).foreach(u =>
    With.logger.debug(
      f"CAMPAIGN a building that must stand fell at ${With.frame}: ${u.unitClass} ${u.tile}, near it: ${With.units.playerOwned.filter(
          n => n != u && n.pixelDistanceEdge(u) < 32 * 13 && n.canAttack
        ).map(n => f"${if (n.isOurs) "our" else "their"} ${n.unitClass} ${n.tile}").mkString(", ")}"
    )
  )

  private def readSpared(brief: Json): scala.Unit = {
    spared = sparedIn(brief)
    sparedAt = Option(brief.at("enemyBuildings")).filter(_ => spared.nonEmpty).map(
      _.asJsonList.asScala.filter(b => spared.contains(b.at("player").asInteger)).map(b =>
        Tile(b.at("tile").at(0).asInteger, b.at("tile").at(1).asInteger).center
      ).toVector
    ).getOrElse(Vector.empty)
  }

  private def sparedIn(brief: Json): Set[Int] = Option(
    brief.at("lose")
  ).filter(_.isArray).map(_.asJsonList.asScala.filter(_.asJsonList.size == 1).map(_.at(0))
    .filter(c =>
      c.at("is").isString && c.at("is").asString == "deaths" && c.at("unit").isString &&
        c.at("unit").asString == "buildings"
    ).flatMap(_.at("players").asJsonList.asScala.map(_.asInteger.intValue)).toSet).getOrElse(Set.empty)

  /** What carries people over water: a Dropship for Terran, else a Shuttle. */
  def transport: ProxyBwapi.UnitClasses.UnitClass = if (With.self.isTerran) ProxyBwapi.Races.Terran.Dropship
  else if (With.self.isZerg) ProxyBwapi.Races.Zerg.Overlord else ProxyBwapi.Races.Protoss.Shuttle

  /** Whether this one flies people about. Of the Overlords only so many as a drop asks for, the same ones until they
    * die: the others watch and hide as ever.
    */
  def carries(u: FriendlyUnitInfo): Boolean = transport(u) && (!With.self.isZerg || carriers.contains(u))
  private var carriers                      = Set.empty[FriendlyUnitInfo]
  def enlist(count: Int, near: Mathematics.Points.Pixel): scala.Unit = if (With.self.isZerg) {
    carriers = carriers.filter(_.alive)
    if (With.self.getUpgradeLevel(ProxyBwapi.Races.Zerg.OverlordDrops) > 0 && carriers.size < count)
      carriers ++= With.units.ours.filter(u =>
        transport(u) && u.complete && !carriers.contains(u)
      ).toVector.sortBy(_.pixelDistanceCenter(near)).take(count - carriers.size)
  }

  /** Whether squads may use this unit. Units under a limit, or kept home by the mission, are left out of planning. */
  def mayRecruit(unit: FriendlyUnitInfo): Boolean = !active || {
    limits.usable(unit.bwapiUnit.getType) && !plan.exists(_.keepOut(unit))
  }

  /** To the bot, one of ours that may not attack is unarmed: it counts for nothing in a battle and keeps away from it.
    */
  def mayAttack(unit: UnitInfo): Boolean =
    !limits.attack.limited || !unit.isOurs || limits.attack.allows(unit.unitClass.bwapiType)

  /** To the bot, one of ours that may not move is as fixed as a building. */
  def mayMove(unit: UnitInfo): Boolean = (
    !limits.move.limited
      || !unit.isOurs
      || unit.unitClass.isBuilding
      || limits.move.allows(unit.unitClass.bwapiType)
  )

  /** To be called on every frame. */
  def onFrame(): scala.Unit = if (active) {
    frameBegan = System.currentTimeMillis
    if (watchdog.isEmpty) watchdog = Some(watch(Thread.currentThread))
    branch.foreach(_.onFrame())
    takeOver()
    careful.foreach(_.onFrame())
    heist.foreach(_.onFrame())
    Climax.onFrame()
    Watch.start()
    if (With.frame                  % 240 == 0) progress()
    if (Repeatable.on && With.frame % 24 == 0) {
      val screen = With.game.getScreenPosition
      With.logger.debug(f"STATE ${With.frame} $state screen ${screen.x} ${screen.y}")
    }
    if (With.frame % 2400 == 0) snapshot()
    if (limits.any) { enforce(); audit() }
    // A script that wants to show something waits for the screen to get there, so it waits as long as we keep the
    // screen on our own people
    if (!With.game.isPaused) plan.flatMap(_.holdScreenOn).foreach(place =>
      With.game.setScreenPosition(
        Math.max(0, place.x - 320 + 32 * (With.frame % 2)),
        Math.max(0, place.y - 190)
      )
    )
    Telemetry.onFrame()
  }

  /////////////////////
  // Log and records //
  /////////////////////

  /** Everything we see of the game, as one number: two games are the same as long as these are. */
  private def state: String = {
    val units = With.game.getAllUnits.asScala
      .map(unit =>
        (
          unit.getID,
          unit.getType,
          unit.getX,
          unit.getY,
          unit.getHitPoints,
          unit.getShields,
          unit.getEnergy,
          unit.getOrder
        ).toString
      )
      .toVector
      .sorted
    val hash = scala.util.hashing.MurmurHash3.orderedHash(units :+ With.self.minerals :+ With.self.gas)
    f"${units.size}%d units $hash%08x"
  }

  /** Enough to rebuild this moment as a map of its own (tools/maps/fixture.py): what we have, and what is no longer
    * where the map put it.
    */
  private def snapshot(): scala.Unit = {
    // Kind, place, and health, shields and energy in percent. Health is never 0
    val ours = With.units.ours
      .filter(unit => unit.complete && !unit.loaded && !unit.isAny(Protoss.Interceptor, Protoss.Scarab))
      .map(unit => {
        val health  = Math.max(1, 100 * unit.hitPoints / Math.max(1, unit.unitClass.maxHitPoints))
        val shields = 100 * unit.shieldPoints / Math.max(1, unit.unitClass.maxShields)
        val energy  = 100 * unit.energy / Math.max(1, unit.energyMax)
        f"[${unit.unitClass.id},${unit.pixel.x},${unit.pixel.y},$health,$shields,$energy]"
      })
    val gone = With.units.dead
      .filterNot(_.isOurs)
      .map(unit => f"[${unit.unitClass.id},${unit.pixel.x},${unit.pixel.y}]")
    val techs = TechType.values
      .filter(tech =>
        tech != TechType.None
          && tech != TechType.Unknown
          && tech.getRace == With.game.self.getRace
          && !tech.whatResearches.equals(UnitType.None)
          && With.game.self.hasResearched(tech)
      )
      .map(_.id)
    val upgrades = UpgradeType.values
      .filter(upgrade =>
        upgrade.getRace == With.game.self.getRace && With.game.self.getUpgradeLevel(upgrade) > 0
      )
      .map(upgrade => s"[${upgrade.id},${With.game.self.getUpgradeLevel(upgrade)}]")
    With.logger.debug(
      "SNAPSHOT " +
        s"""{"frame":${With.frame},"techs":[${techs.mkString(",")}],"upgrades":[${upgrades.mkString(
            ","
          )}],""" +
        s""""minerals":${With.self.minerals},"gas":${With.self.gas},""" +
        s""""ours":[${ours.mkString(",")}],"gone":[${gone.mkString(",")}]}"""
    )
  }

  @volatile private var frameBegan     = System.currentTimeMillis
  private var watchdog: Option[Thread] = None

  /** Says what the bot is busy with whenever one frame takes most of a second. */
  private def watch(main: Thread): Thread = {
    val thread = new Thread(() => {
      var told  = 0L
      var count = 0
      while (count < 12) {
        Thread.sleep(100)
        val began = frameBegan
        if (began != told && System.currentTimeMillis - began > 700) {
          told = began
          count += 1
          val calls = main.getStackTrace
            .map(_.toString)
            .filterNot(line => line.startsWith("java") || line.startsWith("scala."))
            .take(14)
          println(f"CAMPAIGN slow frame ${With.frame}: " + calls.mkString(" < "))
        }
      }
    })
    thread.setDaemon(true)
    thread.start()
    thread
  }

  private var lastMs = System.currentTimeMillis

  /** Whether the game itself joins these two places on foot. Our own ground distances leak over cliffs here and there,
    * and give a way between islands, as in Zerg mission 6. Not for Protoss, whose plans are made for play without this
    * check.
    */
  def sameGround(a: Tile, b: Tile): Boolean = With.self.isProtoss || {
    def region(t: Tile) = Option(With.game.getRegionAt(t.center.x, t.center.y)).filter(_.isAccessible)
    (for (x <- region(a); y <- region(b)) yield x.getRegionGroupID == y.getRegionGroupID).getOrElse(true)
  }

  /** No fighters for gas while something the mission needs, such as Ventral Sacs, is waiting for it: their eggs would
    * take it all.
    */
  var savingGas: Boolean = false

  /** The town has flown to another base (TacticRelocate). */
  var moved: Boolean = false

  /** The mission handed the town over in the air, and it has not landed yet: no other town hall is begun meanwhile
    * (TacticRelocate).
    */
  var townAloft: Boolean = false

  /** Dropships still bring our people to where the town has landed: no drop takes them away. */
  var ferrying: Boolean = false

  /** The enemy's town hall that stands where our town is to land: the army destroys it first. */
  var landingBlocked: Option[Mathematics.Points.Pixel] = None

  /** Where the new town will stand, while its Command Center still flies. */
  var movingTo: Option[Mathematics.Points.Pixel] = None

  /** Frames between two runs of the mission's planning. */
  private var longestGap, recentGap, plannedAt = 0
  def planned(): scala.Unit                    = {
    val gap = if (plannedAt == 0) 0 else With.framesSince(plannedAt)
    longestGap = Math.max(longestGap, gap)
    recentGap = Math.max(recentGap, gap)
    plannedAt = With.frame
    think()
  }

  /** The game waits for the bot, so the bot may take its time. With a fixed 20 ms a frame the units of a large army get
    * their orders too seldom to fight. So the more frames pass before everybody has had his turn, the more time each
    * frame gets.
    */
  private def turn: Int = {
    val c = With.agents.cycleLengths
    if (c.isEmpty) 0 else c.sum / c.size
  }

  private var slowest             = 0
  private def think(): scala.Unit = {
    slowest = Math.max(slowest, turn)
    if (Campaign.active) {
      val ms = Mathematics.Maff.clamp(20 * turn / 6, 20, 70)
      With.configuration.frameTargetMs = ms
      With.configuration.frameLimitMs = ms + 15
    }
  }

  /** Time the bot has spent on its own work since the last report, against the game's. */
  var workedNanos: Long = 0

  /** Every ten seconds of game time: how things stand. The tools read these lines. */
  private def progress(): scala.Unit = {
    showPlayers()
    val now     = System.currentTimeMillis
    val elapsed = Math.max(1, now - lastMs)
    val ours    = With.units.ours
      .filter(unit => !unit.unitClass.isBuilding && !unit.unitClass.isWorker)
      .groupBy(_.unitClass.toString)
      .map { case (name, units) => name + " " + units.size }
      .toVector
      .sorted
      .mkString(", ")
    val pressing = if (With.blackboard.pressOn()) "pressing on" else ""
    With.logger.debug(
      f"CAMPAIGN at ${With.frame} (${240000 / elapsed} fps, bot ${workedNanos / 10000 / elapsed}%%): " +
        f"${With.self.minerals}m ${With.self.gas}g " +
        f"supply ${With.self.supplyUsed200}/${With.self.supplyTotal200} " +
        f"bases ${With.geography.ourBases.size} " +
        f"workers ${With.units.ours.count(_.unitClass.isWorker)} | $ours | " +
        f"enemy units seen ${With.units.enemy.size} " +
        f"buildings ${With.units.enemy.count(_.unitClass.isBuilding)} | " +
        f"goal ${With.blackboard.attackDestination().map(_.tile)} $pressing | " +
        With.blackboard.lastStatus.mkString(" ")
    )
    val men = With.units.ours.filter(u => u.complete && Utilities.UnitFilters.IsWarrior(u)).toVector
    With.logger.debug("CAMPAIGN men: " + men.indices.by(Math.max(1, (men.size + 2) / 3)).map(men(_)).map(u =>
      f"${u.unitClass} ${u.tile} ${u.order} for ${u.squad} by ${With.recruiter.audit.find(_._2.exists(_ == u)).map(_._1)}, ${u.agent.lastAction}, may ${mayRecruit(u)}"
    ).mkString("; "))
    val heroes = With.units.ours
      .filter(_.unitClass.isHero)
      .map(unit => f"${unit.unitClass} ${unit.tile} ${unit.hitPoints}+${unit.shieldPoints}")
    With.logger.debug("CAMPAIGN heroes: " + heroes.mkString("; "))

    val visibleEnemies = With.units.enemy.filter(_.visible)
    With.logger.debug(
      f"CAMPAIGN strength ours ${strength(With.units.ours)}%.1f theirs ${strength(visibleEnemies)}%.1f"
    )
    With.logger.debug(
      f"CAMPAIGN pace: ${With.performance.framesOver35} of ${With.frame} frames over 35 ms; longest gap between two plans $longestGap frames, in the last ten seconds $recentGap; everybody has his turn in $slowest frames, with ${With.configuration.frameTargetMs} ms a frame"
    )
    recentGap = 0
    slowest = 0
    if (With.frame % 1200 == 0) {
      val next   = With.macroSim.queue.take(6).map { case (request, frames) => request + " in " + frames }
      val cannot = With.macroSim.denied.take(6).map { case (request, why) => request + " " + why }
      With.logger.debug(
        "CAMPAIGN next: " + next.mkString(", ") + " | cannot yet: " + cannot.mkString(", ")
      )
    }
    val busy = Watch.told()
    if (240000 / Math.max(1, now - lastMs) < 20) With.logger.debug("CAMPAIGN busy with: " + busy)
    lastMs = now
    workedNanos = 0
  }

  /** What is left of an army after each fight: a new Zealot is 2, a new Dragoon 4, and half as much with half its
    * health.
    */
  def strength(units: Iterable[UnitInfo]): Double =
    units
      .filter(unit => !unit.unitClass.isBuilding && !unit.unitClass.isWorker)
      .map(unit => {
        val price =
          if (unit.unitClass.isHero) 400
          else unit.unitClass.mineralValue + 1.5 * unit.unitClass.gasValue
        price / 50 * unit.totalHealth / Math.max(1, unit.unitClass.maxTotalHealth)
      })
      .sum

  /** The orders of a unit that stands about, and so shoots at whoever comes near. */
  private val restful = Set(Order.PlayerGuard, Order.Guard, Order.Stop, Order.Nothing, Order.HoldPosition)

  /** What each unit of ours was, by its id, when we first saw it being made. */
  private val made = new mutable.HashMap[Int, UnitType]

  /** The limits as they work out in the game: whatever we make, seen while it is being made, however it was ordered. */
  private def audit(): scala.Unit = {
    With.units.ours.foreach(unit => {
      val kind = unit.bwapiUnit.getType
      if (!unit.bwapiUnit.isCompleted && !made.contains(unit.id)) {
        made(unit.id) = kind
        if (
          !limits.build.allows(kind)
          && kind != UnitType.Protoss_Interceptor
          && kind != UnitType.Protoss_Scarab
        ) With.logger.debug(f"CAMPAIGN LIMIT BROKEN at ${With.frame}: $kind is being made")
      }
    })
    if (With.frame % 2400 == 0) report()
  }

  /** "name=count; name=count", the largest first. */
  private def show(counts: Iterable[(String, Int)]): String =
    counts.toVector.sortBy(-_._2).map { case (name, count) => f"$name=$count" }.mkString("; ")

  private def report(): scala.Unit = {
    val madeByKind = made.values.groupBy(_.toString).toVector.map { case (name, units) => (name, units.size) }
    With.logger.debug("CAMPAIGN made: " + show(madeByKind))
    With.logger.debug("CAMPAIGN refused by limits: " + show(refused))
    With.logger.debug("CAMPAIGN limited units acting by themselves: " + show(selfActing))
  }

  /** An enemy it might shoot at by itself. */
  private def foeNear(unit: FriendlyUnitInfo): Option[UnitInfo] = {
    val kind  = unit.unitClass.bwapiType
    val reach = 32 * 4 + Math.max(kind.groundWeapon.maxRange, kind.airWeapon.maxRange)
    Maff.minBy(With.units.enemy.filter(enemy =>
      enemy.visible && !enemy.invincible && enemy.pixelDistanceCenter(unit) < reach
    ))(_.pixelDistanceCenter(unit))
  }

  /** Limited units still act on their own: idle units chase and shoot. Stop what can be stopped, and count the rest. */
  private def enforce(): scala.Unit = With.units.ours.foreach(ours => {
    val unit = ours.bwapiUnit
    val kind = unit.getType
    if (unit.isCompleted && !kind.isBuilding && !unit.isLoaded) {
      val order = unit.getOrder
      if (!limits.move.allows(kind)) {
        // One that may not shoot either is told to stop on every frame while somebody is near: it begins nothing
        // between two orders
        if (!limits.attack.allows(kind) && !kind.isWorker && kind.canAttack && foeNear(ours).isDefined)
          unit.stop()
        else if (order != Order.HoldPosition && With.frame % 8 == 0) unit.holdPosition()
      } else if (!limits.attack.allows(kind) && With.frame % 8 == 0) {
        // A unit at rest shoots at whoever comes near; one that walks does not
        val aiming = order == Order.AttackUnit || order == Order.AttackMove
        val foe    = if (kind.isWorker || !(aiming || restful.contains(order))) None else foeNear(ours)
        val away   = foe.flatMap(enemy => {
          val around = (0 until 16).map(i => ours.pixel.radiateRadians(i * Math.PI / 8, 32 * 5))
          Maff.maxBy(around.filter(pixel =>
            pixel.tile.valid && pixel.tile.walkable
          ))(_.pixelDistance(enemy.pixel))
        })
        away
          .orElse(if (aiming) Some(With.geography.home.center) else None)
          .foreach(pixel => unit.move(pixel.bwapi))
      }

      def count(what: String): scala.Unit = selfActing(what) = selfActing.getOrElse(what, 0) + 1
      if (!limits.attack.allows(kind) && unit.isStartingAttack) count(f"$kind attacked by itself")
      if (!limits.move.allows(kind) && unit.isMoving) count(f"$kind frames moving by itself")
    }
  })

  def onEnd(won: Boolean): scala.Unit = if (active) {
    With.logger.debug(f"CAMPAIGN RESULT $mission ${if (won) "victory" else "defeat"} frame ${With.frame}")
    With.logger.debug("CAMPAIGN sent: " + show(commanded))
    report()
  }
}
