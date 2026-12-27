package Campaign

import bwapi.UnitCommandType._
import bwapi.{CommandGate, GameBuilder, TechType, Unit => BUnit, UnitCommand}
import bwapi.UnitType._
import mjson.Json

import scala.collection.JavaConverters._

/** Checks the limits: first without a game, then on the recorded first frame of one, if there is one, that nothing
  * passes the command gate against them. A tape played back must not pass it either.
  */
object LimitsCheck extends App {
  var failures                                                      = 0
  def check(what: String, actual: Boolean, expected: Boolean): Unit =
    if (actual != expected) {
      failures += 1
      println(f"FAIL $what: $actual")
    }
  def limits(text: String): Limits = Limits.parse(Json.read(text))

  val free = Limits.parse(Json.read("{}"))
  check("no limits", free.allows(Protoss_Zealot, Attack_Move), true)

  val build = limits("""{"build": {"only": ["Zealot"]}}""")
  check("listed unit", build.allows(Protoss_Gateway, Train, Protoss_Zealot), true)
  check("unlisted unit", build.allows(Protoss_Gateway, Train, Protoss_Dragoon), false)
  check("workers exempt", build.allows(Protoss_Nexus, Train, Protoss_Probe), true)
  check("buildings exempt", build.allows(Protoss_Probe, Build, Protoss_Pylon), true)
  check("scarabs exempt", build.allows(Protoss_Reaver, Train, Protoss_Scarab), true)
  check("build limit only builds", build.allows(Protoss_Dragoon, Attack_Move), true)

  check(
    "Archon from Templar",
    build.allows(
      Protoss_High_Templar,
      Use_Tech_Unit,
      target = Protoss_High_Templar,
      tech = TechType.Archon_Warp
    ),
    false
  )
  check(
    "Dark Archon",
    build.allows(
      Protoss_Dark_Templar,
      Use_Tech_Unit,
      target = Protoss_Dark_Templar,
      tech = TechType.Dark_Archon_Meld
    ),
    false
  )
  check(
    "a storm makes nothing",
    build.allows(Protoss_High_Templar, Use_Tech_Position, tech = TechType.Psionic_Storm),
    true
  )

  val listed = limits("""{"build": {"never": ["Photon Cannon", "probe"]}}""")
  check("listed building", listed.allows(Protoss_Probe, Build, Protoss_Photon_Cannon), false)
  check("listed worker", listed.allows(Protoss_Nexus, Train, Protoss_Probe), false)
  check("others", listed.allows(Protoss_Gateway, Train, Protoss_Dragoon), true)

  val attack = limits("""{"attack": {"only": ["Dragoon"]}}""")
  check("may attack", attack.allows(Protoss_Dragoon, Attack_Unit), true)
  check("attack-move", attack.allows(Protoss_Zealot, Attack_Move), false)
  check("patrol", attack.allows(Protoss_Zealot, Patrol), false)
  check(
    "right-click enemy",
    attack.allows(Protoss_Zealot, Right_Click_Unit, target = Zerg_Drone, targetIsEnemy = true),
    false
  )
  check("right-click own", attack.allows(Protoss_Zealot, Right_Click_Unit, target = Protoss_Shuttle), true)
  check("still moves", attack.allows(Protoss_Zealot, Move), true)
  check("hero covered", attack.allows(Hero_Fenix_Zealot, Attack_Unit), false)
  check("storm", attack.allows(Protoss_High_Templar, Use_Tech_Position, tech = TechType.Psionic_Storm), false)
  check("archon merge", attack.allows(Protoss_High_Templar, Use_Tech_Unit, tech = TechType.Archon_Warp), true)
  check(
    "storm by a hero",
    attack.allows(Hero_Tassadar, Use_Tech_Position, tech = TechType.Psionic_Storm),
    false
  )
  check("cannon exempt", attack.allows(Protoss_Photon_Cannon, Attack_Unit), true)

  val move = limits("""{"move": {"never": ["Fenix", "Zealot"]}}""")
  check("walk", move.allows(Protoss_Zealot, Move), false)
  check("attack walks", move.allows(Protoss_Zealot, Attack_Unit), false)
  check("hold", move.allows(Protoss_Zealot, Hold_Position), true)
  check("hero by short name", move.allows(Hero_Fenix_Zealot, Move), false)
  check("hero dragoon form", move.allows(Hero_Fenix_Dragoon, Move), false)
  check("rally walks units out", move.allows(Protoss_Gateway, Set_Rally_Position), false)
  check("pick up a banned unit", move.allows(Protoss_Shuttle, Load, target = Protoss_Zealot), false)
  check("pick up another", move.allows(Protoss_Shuttle, Load, target = Protoss_Dragoon), true)
  check(
    "shuttle clicks a banned",
    move.allows(Protoss_Shuttle, Right_Click_Unit, target = Protoss_Zealot),
    false
  )
  check(
    "shuttle clicks another",
    move.allows(Protoss_Shuttle, Right_Click_Unit, target = Protoss_Dragoon),
    true
  )
  check("recall moves others", move.allows(Protoss_Arbiter, Use_Tech_Position, tech = TechType.Recall), false)
  check("others move", move.allows(Protoss_Dragoon, Move), true)

  // What planning may count on
  check("usable: banned from attack", attack.usable(Protoss_Zealot), false)
  check("usable: Carrier", attack.usable(Protoss_Carrier), false)
  check("usable: storms", attack.usable(Protoss_High_Templar), false)
  check("usable: Observer", attack.usable(Protoss_Observer), true)
  check("usable: may not walk", move.usable(Protoss_Zealot), false)
  check(
    "usable: a Probe that may not attack still mines",
    limits("""{"attack": {"never": ["Probe"]}}""").usable(Protoss_Probe),
    true
  )
  check("usable: free", free.usable(Protoss_Zealot), true)

  Seq(
    """{"build": {"only": ["Zealott"]}}""",
    """{"bild": {}}""",
    """{"move": {"just": ["Zealot"]}}"""
  ).foreach(bad =>
    try {
      limits(bad)
      failures += 1
      println("FAIL accepted " + bad)
    } catch { case _: IllegalArgumentException => }
  )

  /** The command gate itself, on the first frame of a recorded game with a town hall and workers. */
  def checkGate(): scala.Unit = {
    val game  = GameBuilder.createGame()
    val hall  = game.self.getUnits.asScala.find(_.getType.isResourceDepot).get
    val probe = game.self.getUnits.asScala.find(_.getType.isWorker).get
    var heard = Vector.empty[Vector[Int]]
    CommandGate.tape = new CommandGate.Tape {
      override def sent(unit: Boolean, numbers: Int*): Boolean = {
        heard :+= numbers.toVector
        true
      }
    }
    val none = limits(
      """{"build": {"never": ["Probe", "SCV", "Drone"]}, "move": {"never": ["Probe", "SCV", "Drone"]}}"""
    )
    def rule(limits: Limits): CommandGate.Rule = new CommandGate.Rule {
      override def allows(unit: BUnit, command: UnitCommand): Boolean = limits.allows(
        unit.getType,
        command.getType,
        command.getUnitType,
        if (command.getTarget == null) bwapi.UnitType.None else command.getTarget.getType,
        tech = command.getTechType
      )
    }
    CommandGate.rule = rule(free)
    check("a worker walks", probe.move(hall.getPosition), true)
    check("a tape heard it", heard.size == 1, true)
    CommandGate.rule = rule(none)
    check("refused", probe.move(hall.getPosition), false)
    check(
      "refused in a group",
      game.issueCommand(java.util.Arrays.asList(probe), UnitCommand.move(probe, hall.getPosition)),
      false
    )
    check("no tape heard of it", heard.size == 1, true)
    check("a tape under limits", CommandGate.send(game, true, heard.head.toArray, rule(none)), false)
    check("a tape under none", CommandGate.send(game, true, heard.head.toArray, rule(free)), true)
    check("a tape without a rule", CommandGate.send(game, true, heard.head.toArray, null), true)
    var told = ""
    CommandGate.send(
      game,
      true,
      Array(Train.ordinal, hall.getID, -1, 0, 0, Protoss_Dragoon.ordinal),
      new CommandGate.Rule {
        override def allows(unit: BUnit, command: UnitCommand): Boolean = {
          told =
            f"${unit.getID == hall.getID} ${command.getType} ${command.getUnitType} ${command.getTarget}"
          false
        }
      }
    )
    check("a tape's order is read right: " + told, told == "true Train Protoss_Dragoon null", true)
  }
  // The recording comes from JBWAPI and holds the data of a map we may not pass on, so it is not kept here
  if (new java.io.File(GameBuilder.DEFAULT_BUFFER_PATH).exists) checkGate()
  else
    println("SKIPPED the checks of the command gate: no recorded first frame of a game at 3rdparty/jbwapi/" +
      GameBuilder.DEFAULT_BUFFER_PATH)

  println(if (failures == 0) "limits: all checks passed" else f"limits: $failures failed")
  if (failures > 0) System.exit(1)
}
