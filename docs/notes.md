# What was learned

## The camera can block a victory

Mission scripts use "centre view" and wait for the screen to arrive before going on. Mission 2 does this between the death of
the Cerebrate and the victory. The bot's camera moved the screen on every frame, so the script waited for minutes. We played
the same fixture, made from a moment of mission 2, with two cameras. With the old camera the Cerebrate was killed and no
victory followed. With a camera that gives way to the script, the victory came 35 frames after the script had moved the
screen (`bot/src/Debugging/Camera.scala`). We had earlier thought that the bot had wrongly written off the Cerebrate as dead,
and that was mistaken.

A script can also be kept waiting on purpose. The plan for mission 4 holds the screen elsewhere until the heroes are in
place.

## Why one seed did not give one game

- The bot shares out its thinking by the clock, so a busy machine changes what it does. It also ran its battle prediction on
  a second thread and drew unseeded random numbers. We did not test which of these mattered most.
- StarCraft times speech and screen moves by the real clock (`GetTickCount`). In two otherwise equal games of mission 10, the
  same script step came at frame 1578 in one and at frame 2374 in the other.
- `--repeat` replaces both clocks with clocks that count (`bot/src/Performance/Repeatable.scala`, `game/tick.c`) and seeds the
  random numbers.

We checked this with a hash of the visible units, minerals and gas every 24 frames, on a busy machine. With both clocks
replaced, a whole won game of mission 5 (1416 frames), 22,000 frames of mission 8 and 2,900 frames of mission 10 were
identical when played again. With only the bot's clock replaced, a whole lost game of mission 6 (3727 frames) and one of
mission 4 (1242 frames) were identical. Missions 1, 2, 3, 7 and 9 were not compared.

Mission 10 ran at 50 to 65 frames a second with `--repeat` and at 55 to 65 without. We do not know whether the bot plays
better or worse with it.

## Counting wins

- With one version, mission 5 was won in 1 of 6 tries. We found nothing visible that the losses shared and the win lacked.
- Two builds of the same source give jar files that differ as files but have the same contents, so versions are told apart by
  contents.
- People stop games that look lost, so games started by hand are not counted as tries. Only their wins are counted.
- We tried the rule that stops hopeless games on old logs, and it would have cut none of the 21 won games in them, fixtures
  and repeats included. Among the first eleven of those, the longest stretch without a change was 1440 frames, and the rule
  waits for 9600. The script of mission 4 pauses the game for 92 seconds, which is not a hang.

## Mission 6

- When one of our units enters the box at (50,122), the map's triggers send all of player 4's units on suicide
  missions, wherever they lie buried.
- The plan for this mission has the rescued Firebats and the Ghost stand far apart, in separate places, and a Marine wake the
  buried units. Two real games were played this way and both were won, one with seed 4 at frame 82483 and one with seed 3 at
  frame 65841. Both seeds had already got as far as the buried units before, so this is not a win rate from fresh starts.
- Meeting them at (7,121) instead lost all four real games in which it was tried.
- None of eight real games played with the careful plan died before reaching the buried units.
- A console has to be stood on for more than 31 frames, because the map's triggers look only that often.

## Mission 9

We compared two slow games. In one the army marched early and took outlying bases first; it grew to 68 units and both
Cerebrates were killed. In the other it waited, sent 43 units straight at a Cerebrate, got stuck there and lost. That
clearing the outlying bases made the difference is a guess from these two games.

A Cerebrate stays dead only if Zeratul stands in its box when it dies.

## Other things found by playing

- Buildings that a mission gives to the player can lack power, as the Gateway in mission 1 did. They count as built but make
  nothing, so `getWorking` leaves them out.
- An Assimilator given by a mission crashed `Gathering` on every frame, because it had never been a neutral geyser.
- Friendly units and their base may belong to different players, so each place has to be visited.
- Heroes left without orders stand at the front and die.
- Some missions forbid some units. BWAPI's `isUnitAvailable` reports this, and `Campaign.canMake` in
  `bot/src/Campaign/Campaign.scala` also checks everything that a unit requires.
- PurpleWave has a desperation mode that starts when it has no workers, or no minerals left to mine, while the enemy is still
  mining (`bot/src/Planning/Yolo.scala`). Missions without workers would set it off, so it is off in campaign mode.

## The bot's own tests

`python3 tools/tests.py` runs them without playing a game. All of them, including `AttackMoveTest` and `AttackReadinessTest`,
passed when last run.
