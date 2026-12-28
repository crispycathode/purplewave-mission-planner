# PurpleWave, and what we changed in it

This folder is [PurpleWave](https://github.com/dgant/PurpleWave) by Dan Gant (MIT, see `license.md`), at commit `5b7b43cc6` of the
branch `aiide-2026-corrected-submission`. That branch was used because the newest commit of `master` at the time,
`88c1056aa`, did not compile. The libraries that PurpleWave keeps as submodules are copied into `3rdparty/`, at the commits
that branch names:

| Library | Commit |
|---|---|
| jbwapi | `d6003b0` |
| jbweb | `167e456` |
| javajps | `8b91084` |
| mjson | `6c6c5c1` |

Upstream's files keep their own formatting and their Windows line endings, so that a comparison with upstream shows our real
changes only. Most of the changes take effect only in a mission.

## Files that are wholly ours

- `src/Campaign/`: the mission planner
- `src/Performance/Repeatable.scala`: the clock and the random numbers of a repeatable game
- `3rdparty/jbwapi/src/main/java/bwapi/CommandGate.java`: the one place all commands pass, where limits are enforced
- `tests/Campaign/LimitsCheck.scala`: tests of the limits
- `tests/Campaign/ZergStepsTest.scala`: tests of the Zerg build steps
- `tests/Campaign/TerranStepsTest.scala`: tests of the Terran build steps
- `tests/Information/Geography/PoorStartsTest.scala`: tests of which poor starts stay bases
- `.scalafmt.conf`: the format of these files, for [scalafmt](https://scalameta.org/scalafmt/); it leaves upstream's alone
- `UPSTREAM.md`

## Upstream files that we changed

| File | Why |
|---|---|
| `pom.xml` | does not build the Windows program of the combat visualiser |
| `3rdparty/jbwapi/src/main/java/bwapi/Game.java` | every command asks `CommandGate` before it is sent |
| `3rdparty/jbwapi/src/main/java/bwapi/Unit.java` | a refused order returns false to the bot |
| `3rdparty/jbwapi/src/main/java/bwapi/UnitCommand.java` | makes a command from its numbers, to play back a tape |
| `src/Debugging/Camera.scala` | leaves the screen to a mission's own script while that needs it, stays inside the map, and keeps its shots for longer while the game is filmed |
| `src/Information/Battles/Prediction/Simulation/SimulationGrid.scala` | draws its random numbers from the seed in a repeatable game |
| `src/Information/Battles/ProcessingStates/BattleProcessPredict.scala` | no second thread in a repeatable game |
| `src/Information/Geography/Calculations/FindBases.scala` | uses the start locations of `Geography`, keeps poor ones when no other is a base, and as another race places no town hall too near a nearly empty patch |
| `src/Information/Geography/Calculations/UpdateBase.scala` | counts the minerals and gas of a base that lie in another region |
| `src/Information/Geography/Expansions.scala` | in a mission, only sites that are worth a town hall and that a builder can reach |
| `src/Information/Geography/Geography.scala` | home and start locations are where the town halls stand, as a mission's start markers only place the camera |
| `src/Information/Geography/Calculations/FindNatural.scala` | a natural is found also when no enemy has a main |
| `src/Information/Geography/GeographyBuilder.scala` | as another race, gives a base the resources beside it that the map's regions put elsewhere |
| `src/Information/Geography/GeographyCache.scala` | a base of another race that a mission lends us does not count as one of our bases; a map with one base has no other |
| `src/Information/Geography/Types/Base.scala` | remembers its resources that lie in another region |
| `src/Information/Geography/Types/Metro.scala` | works on a map with one main only |
| `src/Information/Grids/Movement/GridWalkableTerrain.scala` | narrow stairs and ramps in indoor missions count as walkable |
| `src/Lifecycle/Main.scala` | the option to run in step with the game, and the seed of a repeatable game |
| `src/Lifecycle/PurpleWave.scala` | calls the mission planner at the start, on each frame and at the end |
| `src/Lifecycle/With.scala` | the players a mission wants destroyed are enemies; a start with no unit of ours |
| `src/Macro/Actions/MacroActions.scala` | asks for no more bases, gas and workers than a mission's map has room for, and counts town halls of Zerg as they are; no new base while a town is still in the air |
| `src/Macro/Actions/Pump.scala` | a building that stands in for the needed one counts |
| `src/Macro/Allocation/Recruiter.scala` | leaves out units that a limit or the mission keeps back |
| `src/Macro/Facts/MacroCounting.scala` | counts the small, rich mineral fields of missions as bases |
| `src/Macro/Gathering/Gathering.scala` | mines at rescued gas buildings, leaves another race's workers alone, sends nobody through the enemy or under his fixed guns |
| `src/Macro/Scheduling/MacroSim.scala` | counts the supply of our own race only |
| `src/Macro/Scheduling/Scheduler.scala` | does not ask for what the mission or a limit forbids, units or research |
| `src/Micro/Actions/Basic/Rally.scala` | no rally points when some units may not move |
| `src/Micro/Actions/Idle.scala` | in a mission, fighters turn back from buildings that must stand |
| `src/Micro/Actions/Combat/Decisionmaking/Root.scala` | Tanks do not siege beside buildings that must stand, nor on a mission's march with nothing near |
| `src/Micro/Actions/Combat/Decisionmaking/FightOrFlee.scala` | the attacking army fights on when the planner says so |
| `src/Micro/Actions/Combat/Spells/PsionicStorm.scala` | Tassadar casts it too |
| `src/Micro/Agency/Commander.scala` | no attack on what a mission wants left standing, and no attack-move beside it |
| `src/Micro/Targeting/FiltersRequired/TargetFilterEnemy.scala` | what must stand, and what is close beside it, is no target |
| `src/Performance/PerformanceMonitor.scala` | uses the clock of `Repeatable`; in a mission slow frames do not put planning off |
| `src/Performance/TaskQueue/TaskQueueSerial.scala` | in a mission, as another race, each run of a queue does at least one task |
| `src/Placement/Access/PlacementQuery.scala` | accepts the places that `ProduceBuilding` finds by itself, and expands to a mission's sites |
| `src/Placement/Architecture/Architecture.scala` | keeps the ways free that a plan names; a gas of a base that lies in another region is one |
| `src/Placement/Generation/CannonRushFinder.scala` | uses the clock of `Repeatable` |
| `src/Placement/Placement.scala` | plans no walls in a mission, which is slow and of use only in multiplayer openings |
| `src/Placement/Walls/WallFinder.scala` | uses the clock of `Repeatable` |
| `src/Planning/Blackboard.scala` | the planner's instructions to the rest of the bot |
| `src/Planning/Yolo.scala` | no all-in attack in a mission |
| `src/ProxyBwapi/Players/PlayerProxy.scala` | a neutral player whom the mission wants destroyed is an enemy |
| `src/ProxyBwapi/UnitInfo/BWAPICachedUnitProxy.scala` | a hatched Zerg unit that the game still calls morphing is not one; a unit that belongs to nobody for a moment keeps its last owner |
| `src/ProxyBwapi/UnitInfo/UnitInfo.scala` | units that a limit forbids to move or attack count as unable to |
| `src/ProxyBwapi/UnitTracking/UnitTracker.scala` | a unit that belongs to nobody is left alone |
| `src/Strategery/Strategist.scala` | in a mission the planner's game plan takes the place of the usual ones |
| `src/Tactic/DefenseDivision.scala` | in a mission, raids are met at the town they are in |
| `src/Tactic/GetDefenseBase.scala` | in a mission, as another race, does not wait at a planned site far from home |
| `src/Tactic/Production/ProduceAddon.scala` | in a mission, builds an add-on only where there is room for it |
| `src/Tactic/Production/ProduceBuilding.scala` | finds a place near home by itself when the planned layouts have no room, also for a second Hatchery; keeps the place of a Terran add-on free, and stays near a town that has moved |
| `src/Tactic/Production/ProduceUnitMorphed.scala` | in a mission only larvae beside minerals become Drones |
| `src/Tactic/Squads/AttackModes.scala` | the mode in which the army goes to a mission's goal |
| `src/Tactic/Squads/SquadAttack.scala` | the army goes where the planner sends it |
| `src/Tactic/Squads/SquadDefendBase.scala` | can guard the nearest way out of the base; as another race does not go far from the base to defend |
| `src/Tactic/Squads/SquadScoutExpansions.scala` | in a mission Overlords do not scout, and nobody does without a base |
| `src/Tactic/Tactician.scala` | adds the planner's tactics, and keeps a garrison at a fortress |
| `src/Tactic/Tactics/DefendAgainstProxy.scala` | in a mission, as another race, a map's own Photon Cannons are no proxies |
| `src/Tactic/Tactics/TacticExpandByLiftoff.scala` | leaves a town alone that a mission hands over in the air |
| `src/Tactic/Tactics/TacticInitialOverlordScout.scala` | in a mission Overlords do not scout |
| `src/Tactic/Tactics/TacticMeldArchons.scala` | also merges the High Templar that the planner names |
| `src/Tactic/Tactics/TacticMonitor.scala` | in a mission Overlords stay at home |
| `src/Tactic/Tactics/TacticOverlords.scala` | in a mission Overlords stay at home, except a few fast ones over a marching army when the enemy has cloaked units |
| `src/Tactic/Tactics/TacticRalph.scala` | in a mission Overlords stay at home |
| `src/Utilities/UnitFilters/IsRecruitableForCombat.scala` | in a mission, flying buildings are not fighters |
| `tests/Information/Geography/FormationPathTest.scala` | skips the checks on real maps when there is no recording of them |
| `tests/Micro/AttackMoveTest.scala` | a stand-in unit gets the field that the bot now reads |
| `tests/Micro/AttackReadinessTest.scala` | the same |

## Upstream files that are left out

- Settings of editors, batch files that start the bot on Windows, tournament configurations, installation
  instructions and scripts: `.idea/`, `.run/`, `*.bat`, `configs/`, `scripts/`, `install/`. PurpleWave's `readme.md` still mentions some of them.
- `3rdparty/apache/`: Maven downloads these libraries.
- `BWAPI.dll` in `configs/` and `3rdparty/jbwapi/it/sc-docker-support/`.
- The recorded first frames of games in `3rdparty/jbwapi/src/test/resources/`, which hold map data that is not ours to pass on.
  `LimitsCheck` and `FormationPathTest` skip a part of their checks without them. To run all of it, put
  `(2)Benzene.scx_frame0_buffer.bin`, `(2)Destination.scx_frame0_buffer.bin` and `(4)Circuit Breaker.scx_frame0_buffer.bin`
  from the JBWAPI commit above into that folder. JBWAPI's own `BWEMTest` and `DrawTest` need them as well.
