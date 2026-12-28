# What was learned

## The camera can block a victory

Mission scripts use "centre view" and wait for the screen to arrive before going on. Mission 2 does this between the death of
the Cerebrate and the victory. If the bot moves the screen on every frame, the script waits for minutes and the victory does
not come, although the Cerebrate is dead. So the bot's camera gives way to the script
(`bot/src/Debugging/Camera.scala`). In a fixture made from a moment of mission 2 the victory then came 35 frames after the
script had moved the screen.

A script can also be kept waiting on purpose. The plan for mission 4 holds the screen elsewhere until the heroes are in
place.

## Why one seed does not give one game

- The bot shares out its thinking by the clock, so a busy machine changes what it does. PurpleWave also runs its battle
  prediction on a second thread and draws unseeded random numbers.
- StarCraft times speech and screen moves by the real clock (`GetTickCount`). In two otherwise equal games of mission
  10, the same script step came at frame 1578 in one and at frame 2374 in the other.
- `--repeat` replaces both clocks with clocks that count (`bot/src/Performance/Repeatable.scala`, `game/tick.c`) and
  seeds the random numbers.

This was checked with a hash of the visible units, minerals and gas every 24 frames, on a busy machine. With both clocks
replaced, a whole game of mission 5 (1416 frames), 22,000 frames of mission 8 and 2,900 frames of mission 10 were
identical when played again. With only the bot's clock replaced, whole games of missions 4 and 6 were too. Missions 1,
2, 3, 7 and 9 were not compared.

Mission 10 ran at 50 to 65 frames a second with `--repeat` and at 55 to 65 without. Whether the bot plays better or worse
with it is not known.

## Counting wins

- One version of the bot can both win and lose the same mission, so one win is not a win rate.
- Two builds of the same source give jar files that differ as files but have the same contents, so versions are told
  apart by contents.
- People stop games that look lost, so games started by hand are not counted as tries. Only their wins are counted.
- The rule that stops hopeless games waits for 9600 frames without a change. The longest such stretch seen in a won game
  was 1440 frames. The script of mission 4 pauses the game for 92 seconds, which is not a hang.

## Mission 6

- When one of our units enters the box at (50,122), the map's triggers send all of player 4's units on suicide
  missions, wherever they lie buried.
- So the plan for this mission has the rescued Firebats and the Ghost stand far apart, in separate places, and a Marine wake
  the buried units. Meeting them all at one place, such as (7,121), loses the party.
- A console has to be stood on for more than 31 frames, because the map's triggers look only that often.

## Mission 9

- An army that marches early and takes the outlying bases first can grow on the way. One that waits and then goes straight at
  a Cerebrate can get stuck there.
- A Cerebrate stays dead only if Zeratul stands in its box when it dies.

## Other things found by playing

- Buildings that a mission gives to the player can lack power, as the Gateway in mission 1 does. They count as built but make
  nothing, so `getWorking` leaves them out.
- An Assimilator given by a mission has never been a neutral geyser, and `Gathering` has to allow for that.
- Friendly units and their base may belong to different players, so each place has to be visited.
- Heroes left without orders stand at the front and die.
- Some missions forbid some units. BWAPI's `isUnitAvailable` reports this, and `Campaign.canMake` in
  `bot/src/Campaign/Campaign.scala` also checks everything that a unit requires.
- PurpleWave has a desperation mode that starts when it has no workers, or no minerals left to mine, while the enemy is still
  mining (`bot/src/Planning/Yolo.scala`). Missions without workers would set it off, so it is off in campaign mode.

## The tests

`python3 tools/tests.py` runs the tests of the tools and of the bot without playing a game.
