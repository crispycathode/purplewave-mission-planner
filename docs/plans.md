# Plan options

A plan is a file `plans/ProtossNN.json` for one mission. It adds to, or replaces, what the bot works out for itself from the
mission's triggers. `tools/play.py` uses the mission's file if there is one. `--plan FILE` gives another file, and
`--plans DIR` another folder of them.

A switch counts as on when its key is in the file, whatever its value.

`plans/options.json` lists the options that `tools/director.py` may change, with their ranges and defaults.

The files named below are in `bot/src/Campaign/`.

| Option | What it does | Read by |
|---|---|---|
| `runners`, `route`, `touch`, `rest` | run a route and fight nothing | `TacticRun.scala` |
| `orders` | standing orders for kinds of units: walk, wait, strike, garrison, work | `TacticOrders.scala` |
| `careful` | a small party creeps up on buried enemies, casts storms from afar and rests in between; `spread` and `gap` place rescued units far off as other targets while the party runs | `Careful.scala` |
| `marks` | where the map buried the enemy, for `careful` | `Careful.scala` |
| `raids` | a few units strike one building with a hero as witness; no game was won with it | `TacticRaid.scala` |
| `production` | what to build, in order | `Production.scala` |
| `production.expand`, `production.gasMost`, `production.gatesPerBase` | new bases by the usual rules, how much gas to gather, and how many Gateways each base is worth | `Production.scala` |
| `army`, `retreat`, `conquer` | clear enemy bases in order with a full army of `army` units, going home to grow when it falls below `retreat` | `Missions.scala` |
| `learn` | how much larger the next army is after one came home beaten | `Missions.scala` |
| `marchAt`, `neverBelow` | how many set out (half as many again after a defeat); a stalled army smaller than `neverBelow` stays at home. This is an alternative to `army` and `retreat`; use one or the other | `Missions.scala` |
| `clearFirst` | enemy places to take before the mission's goals | `Missions.scala` |
| `cannons`, `waitAtHome` | Photon Cannons at each base and weapon upgrades before units; the waiting army guards near home | `Missions.scala` |
| `patience` | after so many seconds without any gain, try the next idea and log it | `Missions.scala` |
| `holdScreen` | keep a mission script waiting by holding the screen elsewhere | `Missions.scala` |
| `escortRoute`, `escortAtOnce` | the way the people to be escorted take, and whether they go at once | `Missions.scala` |
| `keepClear` | boxes of tiles where nothing is built, so that a large army can get out | `Campaign.scala` |
| `auto` | the bot fills in whatever the plan does not say, which is also what happens without a plan file | `AutoPlan.scala` |

Without a plan file, a small party that has a storm caster and no base is given a `careful` plan (`AutoCareful.scala`).
