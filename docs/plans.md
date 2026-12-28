# Plan options

A plan is a file `plans/MISSION.json` for one mission, such as `plans/Protoss04.json`. It adds to, or replaces, what the
bot works out for itself from the mission's triggers. `tools/play.py` uses the mission's file if there is one.
`--plan FILE` gives another file, and `--plans DIR` another folder of them.

The key `why` holds a note for people that says why the plan does what it does. The bot does not read it.

A switch counts as on when its key is in the file, whatever its value.

`plans/options.json` lists the options that `tools/director.py` may change, with their ranges and defaults.

The files named below are in `bot/src/Campaign/`.

| Option | What it does | Read by |
|---|---|---|
| `runners`, `route`, `touch`, `rest` | run a route and fight nothing | `TacticRun.scala` |
| `fight`, `after`, `matrix` | places on the route where the runner does kill what stands about; places where he waits for enemy buildings to be gone; a lift under a captured Science Vessel's Defensive Matrix | `TacticRun.scala` |
| `orders` | standing orders for kinds of units: walk, wait, strike, garrison, work; one with `once` is over when its target is gone, and its units pass to the next; further keys (`energy`, `spread`, `together`, `abreast`, `company`, `meet`, `start`, `end`, `each`, `patience`, `run`, `armed`, `snipe`, `past`, `dig`, `tanks`, `spare` and others) are listed in the comment there | `TacticOrders.scala` |
| `careful` | a small party creeps up on buried enemies, casts storms from afar and rests in between; `spread` and `gap` place rescued units far off as other targets while the party runs; with `templar` any High Templar is the caster | `Careful.scala` |
| `marks` | where the map buried the enemy, for `careful` | `Careful.scala` |
| `raids` | a few units strike one building with a hero as witness; no plan in this repository uses it | `TacticRaid.scala` |
| `production` | what to build, in order | `Production.scala` |
| `production.expand`, `production.gasMost`, `production.gatesPerBase` | new bases by the usual rules, how much gas to gather, and how many Gateways each base is worth | `Production.scala` |
| `army`, `retreat`, `conquer` | clear enemy bases in order with a full army of `army` units, going home to grow when it falls below `retreat` | `Missions.scala` |
| `learn` | how much larger the next army is after one came home beaten | `Missions.scala` |
| `final` | the army size for the goals once every place of `conquer` is taken | `Missions.scala` |
| `regather` | with `final`: a great army that has grown thin comes home also between two far places of `conquer`, not only once all are taken | `Missions.scala` |
| `ranks`, `halts` | the head of a long column waits for its tail; places of `conquer` that count only once most of the army stands there | `Missions.scala` |
| `clearSites` | the army that grows for `conquer` takes the next base site first | `Missions.scala` |
| `lateAt` | after this part of the mission's time the army goes as it is | `Missions.scala` |
| `marchAt`, `neverBelow` | how many set out (half as many again after a defeat); a stalled army smaller than `neverBelow` stays at home. This is an alternative to `army` and `retreat`; use one or the other | `Missions.scala` |
| `clearFirst` | enemy places to take before the mission's goals | `Missions.scala` |
| `cannons`, `waitAtHome` | Photon Cannons at each base and weapon upgrades before units; the waiting army guards near home | `Missions.scala` |
| `patience` | after so many seconds without any gain, try the next idea and log it | `Missions.scala` |
| `visit` | boxes to walk into before the goal, besides those read from the triggers | `Missions.scala` |
| `holdScreen` | keep a mission script waiting by holding the screen elsewhere | `Missions.scala` |
| `escortRoute`, `escortAtOnce` | the way the people to be escorted take, and whether they go at once | `Missions.scala` |
| `keepClear` | boxes of tiles where nothing is built, so that a large army can get out | `Campaign.scala` |
| `goals` | ways to win in place of those read from the mission: a list of ways, each a list of goals | `play.py` |
| `protect` | more units, by number, whose loss loses the mission | `play.py` |
| `drop` | Shuttle drops: who flies, where to, and by which way; the comment there lists its own keys | `Dropping.scala` |
| `settle` | keep a base at each place the goals name | `Missions.scala` |
| `follow`, `lead`, `behind`, `pause` | the others fight where the runners are or will come past, go ahead of them, or clear the route while they stay behind; points where they wait | `Missions.scala` |
| `convoy`, `hurry`, `march` | with `lead`: the others walk the runners' route together; places where they set off without waiting long; whether they attack on the way | `Missions.scala` |
| `together`, `ferryBy`, `ferryTo` | when the Overlord sets out with the one it carries, which way it flies and where it sets him down | `Missions.scala` |
| `posts` | places to hold in place of the guarded ones, from when and with how many | `Missions.scala` |
| `fortress` | before anybody goes to a goal, surround a place with Photon Cannons and grow to full strength; `raze` in it names bases to destroy before the clock starts | `Missions.scala`, `TacticFortress.scala` |
| `carryRoute` | the way the carried thing is taken, under a Science Vessel's Defensive Matrix | `Missions.scala`, `TacticCarry.scala` |
| `fetchAt` | how large the army is before it fetches friends (5 if left out) | `Missions.scala` |
| `dash` | pairs of route points: from the first straight on to the second | `Missions.scala` |
| `handover` | once enough High Templar are ours at a place, a `careful` plan leads the party, and then the planner takes over again | `Campaign.scala` |
| `seize`, `first` | where the first base goes; with `seize` the army clears the place first and the workers go nowhere else | `Economy.scala` |
| `production.hoard` | make nothing beyond the steps, for a mission that asks for money in the bank | `Production.scala` |
| `production.basesMost`, `production.oneBase` | no more bases with minerals than this; no new base at all | `Missions.scala`, `Production.scala` |
| `production.bankAfter`, `production.bankArmy` | after so many places of `conquer`, no more marches: the bank fills, and only so large an army is kept (40 if left out) | `Missions.scala`, `Production.scala` |
| `production.onlyAt` | for the first two minutes only the larvae near this place are used | `Production.scala` |
| `wings` | so many more Overlords fly with the one that carries somebody across water, the first two with a passenger too | `Missions.scala`, `TacticFerry.scala` |
| `siege` | Guardians with escorts take a base apart from its edge | `TacticSiege.scala` |
| `flight` | Dropships fly named people along a route together; with `spots` each of them has a place of his own to stand on, and more flights go until all are done | `TacticFlight.scala` |
| `band`, `then` | with `follow` and `behind`, as Terran: from this frame those who clear the runner's way are led straight on instead of fighting as a squad; where all go together once he has arrived and left us | `Missions.scala`, `TacticRun.scala` |
| `heist` | a mission of several stages without a base: Ghosts, Medics and pilots do the steps of each stage in order; the comment there lists the steps | `Heist.scala` |
| `bombard` | Siege Tanks shell a building on ground nobody can reach, from places below it, with something to let them see it | `TacticBombard.scala` |
| `creep` | dug-in Siege Tanks go forward from post to post with the army around them; no plan in this repository uses it | `TacticCreep.scala` |
| `auto` | the bot fills in whatever the plan does not say, which is also what happens without a plan file | `AutoPlan.scala` |

Without a plan file, a small party that has a storm caster and no base is given a `careful` plan (`AutoCareful.scala`).
