# PurpleWave mission planner

This is [PurpleWave](https://github.com/dgant/PurpleWave), a StarCraft: Brood War bot by Dan Gant, extended with a
mission planner so that it plays the campaigns of StarCraft and Brood War. It plays the real game, version 1.16.1,
through BWAPI, under Wine in Docker. It has won each of the 57 missions at least once: those of the six campaigns, and
the Brood War bonus mission. A mission counts as won if it was won once, so this says nothing about how often the bot
would win it.

From [crispycathode.com](https://crispycathode.com).

## Video

The bot playing all six campaigns, one winning game of each mission: https://www.youtube.com/watch?v=HlgqRzm2Mgg

## Results

### The Protoss campaign of the original StarCraft

One build of the bot, without any plan file, won all ten missions. Each win started from the mission's real start, with no
unit limits.

| Mission | Frame of the win |
|---|---|
| 1 | 20255 |
| 2 | 17138 |
| 3 | 26785 |
| 4 | 54306 |
| 5 | 1354 |
| 6 | 87825 |
| 7 | 34549 |
| 8 | 39227 |
| 9 | 34040 |
| 10 | 23321 |

These are single games, not win rates: another game of the same mission by the same build can be lost, and one of mission 10
was not won. About 24 frames make one second of game time at the Fastest setting.

Some missions were also won under unit limits, again without a plan file. Each entry is one game.

| Limit (`limits/`) | Missions won | Not won |
|---|---|---|
| `zealots-only` | 1, 2, 5 | |
| `dragoons-only` | 1, 5, 7, 10 | |
| `only-dragoons-move` | 3 | |
| `zealots-may-not-attack` (and no Photon Cannons) | 2, 3, 5 | |
| `dragoons-may-not-attack` | 1, 5 | 4, 10 |

In mission 5 the bot makes no fighting units, so a limit on building asks nothing of it there. These wins came from several
versions of the bot.

The same build that won the ten missions also won the campaign's tutorial map, which it had not been developed on (frame
21545). The game cannot read that map as it is, so `make_maps.py` raises its format version from 57
to 59 and adds the three settings sections that the newer version needs, each saying to use the game's own values. Nothing
else in the map is changed.

The logs and replays of these games are not published.

### The other campaigns

After the ten Protoss missions, the bot was set to the original Terran and Zerg campaigns and to the Protoss, Terran and
Zerg campaigns of Brood War, with the Brood War bonus mission. The aim was one win for each mission. Every one of the 47
missions was won at least once, from its real start and with no unit limits.

These wins are not like the ten above. Most missions took many tries. The bot was changed between tries, so different
versions of it won different missions, and no single build won them all. Most missions were won with a plan file
in `plans/`, written with knowledge of the map; the table says which. Each entry is one game and says nothing about how
often the bot would win.

| Campaign | Mission | Frame of the win | Plan file |
|---|---|---|---|
| Terran | 1 | 7419 | none |
| Terran | 2 | 13426 | none |
| Terran | 3 | 29057 | none |
| Terran | 4 | 3457 | yes |
| Terran | 5 | 24348 | yes |
| Terran | 6 | 16149 | yes |
| Terran | 7 | 1315 | yes |
| Terran | 8 | 51501 | yes |
| Terran | 9 | 38656 | yes |
| Terran | 10 | 39254 | yes |
| Zerg | 1 | 19024 | none |
| Zerg | 2 | 21929 | none |
| Zerg | 3 | 32788 | none |
| Zerg | 4 | 28572 | yes |
| Zerg | 5 | 41742 | yes |
| Zerg | 6 | 32032 | none |
| Zerg | 7 | 42466 | none |
| Zerg | 8 | 51234 | yes |
| Zerg | 9 | 58669 | none |
| Zerg | 10 | 41429 | none |
| Brood War Protoss | 1 | 49897 | yes |
| Brood War Protoss | 2 | 28523 | none |
| Brood War Protoss | 3 | 34652 | yes |
| Brood War Protoss | 4 | 5860 | yes |
| Brood War Protoss | 5 | 22274 | yes |
| Brood War Protoss | 6 | 14104 | yes |
| Brood War Protoss | 7 | 19556 | yes |
| Brood War Protoss | 8 | 36935 | yes |
| Brood War Terran | 1 | 16828 | yes |
| Brood War Terran | 2 | 20596 | yes |
| Brood War Terran | 3 | 46075 | yes |
| Brood War Terran | 4 | 45217 | yes |
| Brood War Terran | 5 (version 5a) | 59051 | yes |
| Brood War Terran | 6 | 26250 | yes |
| Brood War Terran | 7 | 26562 | yes |
| Brood War Terran | 8 | 33983 | yes |
| Brood War Zerg | 1 | 9360 | yes |
| Brood War Zerg | 2 | 27915 | yes |
| Brood War Zerg | 3 | 74322 | yes |
| Brood War Zerg | 4 | 34948 | yes |
| Brood War Zerg | 5 | 72395 | yes |
| Brood War Zerg | 6 | 33251 | yes |
| Brood War Zerg | 7 | 69442 | yes |
| Brood War Zerg | 8 | 41892 | yes |
| Brood War Zerg | 9 | 26064 | yes |
| Brood War Zerg | 10 | 62834 | yes |
| Brood War | Bonus mission | 13143 | yes |

Some notes on these games:

- Brood War Zerg mission 4 has six versions, one for each number of Command Centers infested in mission 3. Mission 3 was
  won with none infested, and mission 4 was played in the version that follows from that (`XZerg04a`).
- The plan for Brood War Terran mission 3 needs `--speed 42`, and a long limit because the game then runs slowly:
  `python3 tools/play.py XTerran03 --speed 42 --limit 2700`. At the usual speed the mission's script hands over the base
  too late.
- Several wins were narrow.
- The code in this repository is the merged work of all those versions. Most of the wins have not been repeated on it.
- InsanityBot by Joshua Nestman (insanityspreadr) completed the Brood War Terran campaign first, in April 2023
  ([videos](https://www.youtube.com/playlist?list=PL_4G4LQw67xkLgibr62fPyf1C4alYJ7ki)).

## Conditions

- Some plans used knowledge of the map. With or without a plan, the bot is also given a summary of the mission's own file at
  the start of each game, including its triggers and where its units are placed (`tools/maps/brief.py`).
- Each mission was run as its own map, without the campaign menu around it.
- The bot read the game's data directly and did not look at the screen.
- Fog of war was on and no cheats were used.

## What is not included, and why

- StarCraft 1.16.1, its maps and its music. They belong to Blizzard.
- The base Docker image named in the `FROM` line of `game/Dockerfile`. It holds the game, BWAPI 4.4.0, Wine and bwheadless.
  You make it yourself; what it must hold is listed below.
- A 32-bit Windows Java 8 runtime, which you supply in `game/jre/`. We used the Azul Zulu win32 JRE.

Without these, the bot's jar still builds and the unit tests still run (one of the Python tests also needs the mission
maps), but no game can be played.

To make your own base image, `game/Dockerfile` and `game/run.sh` expect the following in it:

- StarCraft 1.16.1 in `/opt/starcraft`, with its `maps/` folder, a `bwapi-data/` folder and `bwheadless.exe` beside
  `StarCraft.exe`;
- BWAPI 4.4.0's `BWAPI.dll` at the path that `game/run.sh` copies it from;
- Wine able to run 32-bit Windows programs, Xvfb, ffmpeg with the libx264 encoder, and bash.

## Requirements

- Linux and Docker.
- Python 3.
- Each game takes up to 3 processor cores and 2.5 GB of memory.

## Build and play

Build the bot. This uses a Maven image in Docker and downloads the libraries the first time.

```
tools/build_bot.sh
```

To play, first build the game image, with your base image and `game/jre/` in place:

```
docker build -t pw-campaign:dev game
```

Then bring the mission files from your own copy of StarCraft. The missions are inside the game's data archives, each as a
file `staredit/scenario.chk` in a folder of its own. The folders of the campaigns are `protoss`, `terran` and `zerg` for the
original game, and `EXPProtoss`, `EXPTerran` and `EXPZerg` for Brood War, all in the folder `campaign`. Extract them with an
MPQ tool and keep these folders as they are, because the import script takes the missions' names from them. Then give it the
folder that holds them, which may be `campaign` or the folder of one campaign. It copies each mission to `private/chk/`, and
the second script wraps them as maps in `private/maps/`:

```
python3 tools/maps/import_missions.py /path/to/extracted/campaign
python3 tools/maps/make_maps.py
```

The names are `Protoss01`, `Terran01`, `Zerg01` and so on for the original campaigns, with an `X` in front for Brood War
(`XProtoss01`). Three Brood War names differ: the fifth Terran mission is `XTerran05a` or `XTerran05b`, the fourth Zerg
mission is `XZerg04a` to `XZerg04f`, and the bonus mission is `XBonus`. The game's data has twelve files for the original
Terran campaign, which plays only ten of them. The script leaves out the other two and numbers the ten as the campaign does.

Then play a mission:

```
python3 tools/play.py Protoss05 --out out/try1 --seed 1    # one game, stopped after 900 seconds unless --limit says otherwise
python3 tools/diagnose.py out/try1                         # what went wrong, and when
python3 tools/watch.py                                     # warnings from the games being played now
```

The longest missions need a longer `--limit` than the default. At the default speed 900 seconds are at most 75,000 frames,
and often far fewer, because the bot slows the game down when many units are on the map. The tables above show how many
frames each win took; `--limit 2700` leaves room for most of them.

`--film` also makes `film.mp4`, with one picture for every frame of the game. It uses a small library (`game/film.c`)
that is loaded into the game's process and patches the game's one drawing call, so that each finished picture is copied.
So that they are not in the pictures, it also stops BWAPI from drawing the bot's debug shapes and texts, and blanks the
lines with which BWAPI and the launcher greet. It never changes play. `game/build_film.sh` builds it as `game/film.dll`.
Filming also needs `ffprobe` on your own machine. With `--sound` and `--speed 42` it records the game's sound as well
(`sound.flac`), for which the base image also needs PulseAudio and Python 3. The film and the sound are kept only if the
game is won. Both hold Blizzard's work, so they must not be committed either.

A run folder holds `bot.log`, `video.mp4`, `run.json` (what was played, and the result) and, if the game ended by
itself, the replay. A win also keeps its `bot.jar`. At most six games run at once on a machine (the environment variable
`PW_MAX_GAMES` changes this), and others wait. `--out` must be a new folder.

Maps, replays, StarCraft's files and the Docker images must not be published or committed. `private/`, `out/`, `build/` and
`wins/` are kept out of git for this reason.

## Plans

Without help, the bot reads a mission's own triggers and works out what to do. A file `plans/MISSION.json`, such as
`plans/Protoss04.json`, adds what it did not work out. `play.py` uses the mission's file in `plans/` if there is one;
`--plan FILE` uses another, and `--plans DIR` with an empty folder plays without any. The options are listed in
[docs/plans.md](docs/plans.md).

`python3 tools/maps/route.py RUN_DIR Protoss09 66,118 83,8` finds a route on foot between tiles, where `RUN_DIR` is a run of
that same mission. `python3 tools/maps/dossier.py Protoss09` writes a summary of a mission to `private/dossiers/`.

## Fixtures

A fixture is a map made from a moment of a played game, used to practise one part without playing the rest. A win on a
fixture does not count as a win of the mission.

```
python3 tools/maps/fixture.py out/try8 7200 Protoss08-mid    # out/try8 being a game of mission 8
python3 tools/play.py Protoss08-mid
```

A fixture starts from the last snapshot at or before the given frame; the bot logs one every 2400 frames. Our units, money
and research are kept. Timers, and what the enemy had built or trained since the start, are not.

## Trials

`trials.py` plays a queue of games until each mission in it has been won once.

```
python3 tools/trials.py freeze base                                  # keep the current jar and plans
python3 tools/trials.py play first --missions 6,9 --frozen base      # at most 8 tries each (--tries)
python3 tools/trials.py stop first                                   # start no more games; the same play command goes on
python3 tools/trials.py table                                        # results by mission, limits and version
python3 tools/trials.py wins                                         # the missions won so far
```

- A mission already won under the same limits is not played again, whichever version won it. `--force` plays it anyway.
- Lost tries are remembered by version: bot code, map, plan, limits and settings. A changed plan affects only its own mission.
- Games that are frozen or hopeless are stopped early, by the rule in `tools/stop-rule.json`. Crashes do not count as tries.
- `--all` plays every try, to measure how often a version wins.

`python3 tools/tests.py` runs the project's own tests and skips those whose inputs have not changed since they passed.

## Repeatable games

Normally one seed does not give one game. With `--repeat`, the same seed, jar and plan do.

```
python3 tools/play.py Protoss05 --repeat --seed 1
python3 tools/trials.py play rep --missions 6 --frozen base --repeat    # each seed once
python3 tools/trials.py replay out/rep-p06-1                            # play a win again and say whether it matched
```

Any change to the bot, the plan or the seed gives a different game. [docs/notes.md](docs/notes.md) says how far this was
checked.

## The search

`tools/director.py` is given a mission and no plan. It plays two seeds, and after a loss it goes back to the last moment that
was still good and tries something else from there: other random numbers, or an option from `plans/options.json` that helps
against what went wrong. When a moment keeps failing, it goes further back. A game in progress cannot be saved and loaded,
so it plays the same seed again, sends what the bot sent before without the bot's thinking (`Tape.scala`), and lets the bot
take over at the chosen frame (`Branch.scala`). Every line it plays is one unbroken game from the real start.

```
python3 tools/director.py win Protoss02 --name search1 --games 12      # until the first win; the same command goes on
python3 tools/director.py show search1                                 # where each line branched and what came of it
python3 tools/director.py fight search1 3 9600 12000 --games 12        # line 3 up to frame 9600, then 12 ways on to 12000
python3 tools/director.py same out/search1-1 out/search1-3             # up to which frame two games were the same
```

## Unit limits

`play.py --limits limits/zealots-only.json`, or `trials.py play ... --limits none,limits/zealots-only.json`. A limits file
says which units may be built, moved or made to attack:

```
{"build": {"only": ["Zealot"]}, "attack": {"never": ["Dragoon"]}}
```

Workers and buildings are always allowed unless `never` names them. Every command the bot sends is checked, so a forbidden
one does not reach the game. An unknown unit name blocks all commands. The bot also plans with the limits: it makes no units
that may not walk or fight, and no buildings that lead only to them. The limits are about what the bot does, not what it
owns: units that a mission gives it may be used unless `move` or `attack` says otherwise.

Units can still act by themselves. One that may not attack keeps clear of enemies, but one that may not move either stays
where it is and shoots at whatever comes near. A game under limits logs what it made (`CAMPAIGN made`), the commands that
were refused, the shots that units took by themselves, and `LIMIT BROKEN` if a forbidden unit was ever seen being made.

## How it is divided

| Layer | Where | What it knows |
|---|---|---|
| Plans | `plans/` | one mission each |
| Orders and production | `TacticOrders`, `TacticRun`, `Production` in `bot/src/Campaign/` | how to carry out what a plan asks |
| Solver | `Missions.scala`, `CampaignGameplan.scala` | any mission, from its triggers; used where no plan says otherwise |
| Limits | `Limits.scala` | which commands may pass, whoever gives them |
| Harness | `tools/play.py`, `trials.py`, `version.py` | running, stopping, remembering and counting games |
| Search | `tools/director.py` | plays a mission until it is won, going back to the last good moment after a loss |

The rest of `bot/` is PurpleWave itself. [bot/UPSTREAM.md](bot/UPSTREAM.md) lists what we changed. What we learned on the way
is in [docs/notes.md](docs/notes.md).

## Credits

- [PurpleWave](https://github.com/dgant/PurpleWave) by Dan Gant, taken from upstream commit `5b7b43cc6`.
- JBWAPI, BWEM, JBWEB and BWAPI.

PurpleWave by Dan Gant was extended by Claude AI agents, with a person nudging them and giving suggestions.

## Licence

Our own code is under the MIT licence; see [LICENSE](LICENSE). The licences of PurpleWave and the libraries are given in
[NOTICE.md](NOTICE.md).

StarCraft and Brood War are trademarks of Blizzard Entertainment. This project is not affiliated with or endorsed by
Blizzard.
