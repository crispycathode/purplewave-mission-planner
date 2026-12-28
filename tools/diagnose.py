#!/usr/bin/env python3
"""Say what went wrong in a run, and when, from its log.

Without arguments it prints a table of all runs in out/. It also works on logs that are still being
written. Thresholds are in frames, 24 to a second.
"""

import argparse
import glob
import hashlib
import json
import os
import re
import subprocess
from collections import Counter, namedtuple

from project import CONTAINER_PREFIX, ROOT, read_json, read_log

LINE_EVERY = 240  # frames between two progress lines of the bot

# What one progress line says
Sample = namedtuple(
    "Sample", "frame minerals gas supply room bases workers units foes goal status line"
)
# `lines` are the log lines that support the warning
Warning = namedtuple("Warning", "kind frame text lines")

# Which problem each kind of warning points to
PROBLEMS = {
    "exception": "bot exception",
    "no path": "unreachable goal",
    "economy": "silent waiting: production",
    "workers": "silent waiting: production",
    "queue": "silent waiting: production",
    "airlift": "silent waiting: shuttles",
    "stuck": "silent waiting: army",
    "flipping": "indecision",
    "dead target": "victory not triggered",
    "losses": "losing fights",
    "party": "small party dying",
    "hero": "protected hero lost",
}

PROGRESS = re.compile(
    r"CAMPAIGN at (\d+) .*?: (\d+)m (\d+)g supply (\d+)/(\d+) bases (\d+) workers (\d+) "
    r"\| (.*?) ?"
    r"\| enemy units seen \d+ buildings (\d+) "
    r"\| goal (?:None|Some\(\[(\d+), (\d+)\]\))[^|]*"
    r"\| ?(.*)"
)
ENDED = re.compile(r"Game ended in (victory|defeat)|CAMPAIGN RESULT \S+ (victory|defeat)")

# Units by the game's own numbers
HEROES = {
    10: "Hero Gui Montag",
    16: "Hero Sarah Kerrigan",
    17: "Hero Alan Schezar",
    19: "Hero Jim Raynor Vulture",
    20: "Hero Jim Raynor Marine",
    21: "Hero Tom Kazansky",
    22: "Hero Magellan",
    23: "Hero Edmund Duke Tank Mode",
    25: "Hero Edmund Duke Siege Mode",
    27: "Hero Arcturus Mengsk",
    28: "Hero Hyperion",
    29: "Hero Norad II",
    48: "Hero Torrasque",
    49: "Hero Matriarch",
    51: "Hero Infested Kerrigan",
    52: "Hero Unclean One",
    53: "Hero Hunter Killer",
    54: "Hero Devouring One",
    55: "Hero Kukulza Mutalisk",
    56: "Hero Kukulza Guardian",
    57: "Hero Yggdrasill",
    74: "Hero Dark Templar",
    75: "Hero Zeratul",
    76: "Hero Tassadar Zeratul Archon",
    77: "Hero Fenix Zealot",
    78: "Hero Fenix Dragoon",
    79: "Hero Tassadar",
    80: "Hero Mojo",
    81: "Hero Warbringer",
    82: "Hero Gantrithor",
    86: "Hero Danimoth",
    87: "Hero Aldaris",
    88: "Hero Artanis",
    98: "Hero Raszagal",
    99: "Hero Samir Duran",
    100: "Hero Alexei Stukov",
    102: "Hero Gerard DuGalle",
    104: "Hero Infested Duran",
}
FIRST_BUILDING = 106
NOT_ARMY = {
    "Interceptor", "Scarab", "Shuttle", "Observer", "Larva", "Egg", "Overlord", "Cocoon",
    "Lurker Egg", "Broodling", "Dropship", "Science Vessel", "Nuclear Missile",
}  # fmt: skip
# The same units and the workers by number, as snapshots name them
NOT_ARMY_IDS = {7, 9, 11, 14, 35, 36, 40, 41, 42, 59, 64, 69, 73, 84, 85, 97}
# An army is measured in Zealots, of two supply. Every Protoss unit counts one, as the thresholds
# were set on Protoss games
WEIGHT = {
    "Zergling": 0.25,
    "Scourge": 0.25,
    **dict.fromkeys(("Hydralisk", "Infested Terran", "Marine", "Firebat", "Medic", "Ghost"), 0.5),
}

TILE = 32  # pixels


def whole(number):
    return int(number) if number == int(number) else number


def apart(a, b):
    return ((a[0] - b[0]) ** 2 + (a[1] - b[1]) ** 2) ** 0.5


def army(sample):
    return whole(
        sum(
            count * WEIGHT.get(unit, 1)
            for unit, count in sample.units.items()
            if unit not in NOT_ARMY
        )
    )


def lost(before, after):
    """How many fighting units died between two samples, at least."""
    return whole(
        sum(
            max(0, count - after.units[unit]) * WEIGHT.get(unit, 1)
            for unit, count in before.units.items()
            if unit not in NOT_ARMY
        )
    )


def army_places(snapshot):
    """Where our fighting units stand, in tiles."""
    return [
        (unit[1] / TILE, unit[2] / TILE)
        for unit in snapshot["ours"]
        if unit[0] < FIRST_BUILDING and unit[0] not in NOT_ARMY_IDS
    ]


class Run:
    """What the log of one game says, sorted by kind of line."""

    def __init__(self, path):
        self.path = path
        self.name = os.path.basename(os.path.abspath(path))
        try:
            settings = read_json(f"{path}/read/campaign.json")
        except (OSError, ValueError):
            settings = {}
        try:
            log = read_log(f"{path}/bot.log")
        except OSError:
            log = ""
        self.read(log, settings.get("mission", "?"), settings.get("brief", {}))

    @classmethod
    def of(cls, log, mission="?", brief=None):
        """A run from the text of a log, without a folder."""
        run = cls.__new__(cls)
        run.path = run.name = "-"
        run.read(log, mission, brief or {})
        return run

    def read(self, log, mission, brief):
        self.mission = mission
        self.brief = brief
        self.samples = []
        self.shots = []  # (snapshot, line)
        self.next = []  # (frame, line) of what the bot means to build next
        self.paths = []  # (frame, line)
        self.crashes = []  # (frame, line, the lines after it)
        self.result = None
        self.frame = 0

        lines = log.split("\n")[:-1]  # the last one may be half written
        for number, line in enumerate(lines):
            stamp = re.match(r"(\d+) \| \d+:\d\d \| ", line)
            frame = int(stamp[1]) if stamp else self.frame
            self.frame = max(self.frame, frame)
            self.read_line(line, frame, lines[number : number + 5])

    def read_line(self, line, frame, with_following):
        if "CAMPAIGN at " in line:
            self.read_progress(line)
        elif "SNAPSHOT {" in line:
            try:
                self.shots.append((json.loads(line[line.index("{") :]), line))
            except ValueError:
                pass
        elif "CAMPAIGN next: " in line:
            self.next.append((frame, line))
        elif re.search(r"CAMPAIGN path to (bring|destroy|rescue|kill|carry) ", line):
            self.paths.append((frame, line))
        elif "An exception was thrown" in line:
            # This one happens at the start of every mission and does no harm
            harmless = "starting location was not assigned"
            if not any(harmless in near for near in with_following[:4]):
                self.crashes.append((frame, line, with_following[1:]))
        elif ended := ENDED.search(line):
            self.result = ended[1] or ended[2]

    def read_progress(self, line):
        found = PROGRESS.search(line)
        if not found:
            return
        units = Counter()
        for entry in found[8].split(", "):
            if " " in entry:
                name, count = entry.rsplit(" ", 1)
                units[name] = int(count)

        status = found[12]
        goal = (int(found[10]), int(found[11])) if found[10] else None
        if "Resting" in status and self.samples:  # a place to rest is not a change of goal
            goal = self.samples[-1].goal
        numbers = [int(number) for number in found.groups()[:7]]
        self.samples.append(Sample(*numbers, units, int(found[9]), goal, status, line))

    def windows(self, frames):
        """Every stretch of samples this long, by its last sample."""
        first = 0
        for last, sample in enumerate(self.samples):
            while first < last and self.samples[first + 1].frame <= sample.frame - frames:
                first += 1
            if sample.frame - self.samples[first].frame >= frames:
                yield self.samples[first : last + 1]


# Each check yields a Warning for every moment at which it holds, using nothing later than that
# moment.


def crashes(run):
    for frame, line, following in run.crashes:
        what = " ".join(text.split("| ")[-1].strip() for text in following if text.strip())
        yield Warning("exception", frame, f"uncaught exception: {what[:160]}", [line])


def no_path(run):
    bad = [(frame, line) for frame, line in run.paths if "NO GROUND PATH" in line]
    if not bad:
        return
    frame, line = bad[0]
    after = next((sample for sample in run.samples if sample.frame > frame), None)
    if after and not re.search("Airlift|Flying", after.status):
        text = f"no ground path to {len(bad)} of {len(run.paths)} goal places"
        yield Warning("no path", frame, f"{text}, and no airlift planned", [line, after.line])


def economy(run):
    """Money that is not spent, on units or on workers."""
    for window in run.windows(1920):
        first, last = window[0], window[-1]
        if not first.bases or not last.bases or last.supply >= 190:
            continue
        money = [sample.minerals for sample in window]

        # Supply is also flat when losses match production, which is a fight and not a stall
        losses_seen = sum(lost(a, b) for a, b in zip(window, window[1:]))
        supply_flat = (
            losses_seen <= 2
            and max(sample.supply for sample in window) - first.supply <= 1
            and first.supply - last.supply <= 2
        )
        piling_up = last.minerals >= 300 and (
            last.minerals - first.minerals >= 150 or min(money) >= 250
        )
        if supply_flat and piling_up:
            state = "blocked" if last.supply >= last.room - 1 else "flat"
            text = (
                f"money piles up, supply {state}: {first.minerals}m to {last.minerals}m "
                f"while supply {first.supply} to {last.supply} since frame {first.frame}"
            )
            yield Warning("economy", last.frame, text, [first.line, last.line])

        no_more_workers = max(sample.workers for sample in window) <= first.workers
        if last.workers < 14 and no_more_workers and min(money[1:]) >= 100:
            text = f"workers stay at {last.workers} with money for more since frame {first.frame}"
            yield Warning("workers", last.frame, text, [first.line, last.line])


def flipping(run):
    """Back at a target far from the one it left it for.

    Targets in the same enemy base do not count.
    """
    seen = []
    for sample in run.samples:
        if not sample.goal or (seen and apart(seen[-1].goal, sample.goal) <= 40):
            continue
        seen.append(sample)
        back = next((old for old in seen[:-2] if apart(old.goal, sample.goal) <= 15), None)
        if back:
            between = seen[-2]
            text = (
                f"goal went {list(back.goal)} to {list(between.goal)} "
                f"and back to {list(sample.goal)}"
            )
            yield Warning("flipping", sample.frame, text, [back.line, between.line, sample.line])


def middle(snapshot):
    """The middle of our army, in tiles, or an empty list without one."""
    at = army_places(snapshot)
    if not at:
        return at
    return sorted(x for x, _ in at)[len(at) // 2], sorted(y for _, y in at)[len(at) // 2]


def stuck(run):
    """Neither units nor goal change, or the army does not move although its goal is far away."""
    for window in run.windows(2880):
        first, last = window[0], window[-1]
        same = all(sample.goal == first.goal and sample.units == first.units for sample in window)
        if first.goal and same and army(first):
            text = (
                f"nothing gained or lost since frame {first.frame} "
                f"with the goal at {list(first.goal)}"
            )
            yield Warning("stuck", last.frame, text, [first.line, last.line])

    for three in zip(run.shots, run.shots[1:], run.shots[2:]):
        begin, _, end = (snapshot["frame"] for snapshot, _ in three)
        goals = {sample.goal for sample in run.samples if begin <= sample.frame <= end}
        at = [middle(snapshot) for snapshot, _ in three]
        if len(goals) != 1 or None in goals or not all(at):
            continue
        goal = goals.pop()
        if apart(at[2], goal) > 15 and max(apart(at[0], place) for place in at) < 6:
            text = (
                f"army stays near [{at[2][0]:.0f}, {at[2][1]:.0f}] since frame {begin}, "
                f"{apart(at[2], goal):.0f} tiles from its goal {list(goal)}"
            )
            lines = [sample.line for sample in run.samples if sample.frame in (begin, end)]
            yield Warning("stuck", end, text, lines)


def losses(run):
    """An army that lost two fifths of itself in 4800 frames."""
    for number, now in enumerate(run.samples):
        recent = [
            sample
            for sample in run.samples[max(0, number - 20) : number + 1]
            if sample.frame >= now.frame - 4800
        ]
        most = max(recent, key=army)
        after = recent[recent.index(most) :]
        falls = [lost(a, b) for a, b in zip(after, after[1:])]
        if most.bases and army(most) >= 8 and army(now) <= 0.6 * army(most):
            how = "in a trickle" if sum(fall > 0 for fall in falls) >= 5 else "at once"
            text = (
                f"army {army(most)} to {army(now)} since frame {most.frame}, "
                f"{sum(falls)} lost {how}"
            )
            yield Warning("losses", now.frame, text, [most.line, now.line])


def party(run):
    """Without a base nobody is replaced, so a third of the party gone early decides the mission."""
    start = next((sample for sample in run.samples if army(sample)), None)
    for sample in run.samples:
        if sample.bases or not start or sample.frame > 7200:
            break
        if army(sample) <= army(start) * 2 / 3:
            text = f"party of {army(start)} is down to {army(sample)} with no base"
            yield Warning("party", sample.frame, text, [start.line, sample.line])


def heroes(run):
    protected = {HEROES.get(unit) for unit in run.brief.get("protect", [])} - {None}
    for name in protected:
        for before, after in zip(run.samples, run.samples[1:]):
            if before.units[name] > after.units[name]:
                text = f"{name} is gone, whom the mission says to protect"
                yield Warning("hero", after.frame, text, [before.line, after.line])


def airlift(run):
    """Shuttles that never bring anybody ashore."""
    since = None  # the first sample of this airlift
    full = None  # the first at which both the Shuttles and the army were ready
    for sample in run.samples:
        lift = re.search(r"Airlift: (\d+) ashore, (\d+) waiting", sample.status)
        nobody_ashore = lift and lift[1] == "0"
        if not nobody_ashore and "Flying straight in" not in sample.status:
            since = full = None
            continue
        since = since or sample

        # Building Shuttles and an army takes minutes; standing ready with both does not
        ready = lift and int(lift[2]) >= 12 and sample.units["Shuttle"]
        full = (full or sample) if ready else None

        too_long_ready = full and sample.frame - full.frame >= 2400
        if sample.frame - since.frame >= 6000 or too_long_ready:
            first = full if too_long_ready else since
            text = (
                f"airlift with nobody ashore since frame {first.frame}, "
                f"Shuttles {sample.units['Shuttle']}"
            )
            yield Warning("airlift", sample.frame, text, [first.line, sample.line])


def requests(part):
    """(name, whole text) of each request in one half of a line "CAMPAIGN next"."""
    for item in part.split("Buildable ")[1:]:
        item = item.strip(" ,")
        yield re.split(r" @ | after | \(Our | in \d| (?=Missing\w+$)", item)[0], item


def waiting(line):
    """The requests on this line that are due now or were refused."""
    now, _, cannot = line.split("CAMPAIGN next: ")[1].partition(" | cannot yet: ")
    found = {
        f"{name} due now"
        for name, item in requests(now)
        if item.endswith(" in 0") and "(Our " not in item
    }
    for name, item in requests(cannot):
        reason = item.split()[-1]
        # Upgrades take turns in one building, so one of them waiting for it is normal
        its_turn = " lvl " in item and reason == "MissingProducer"
        if reason.startswith("Missing") and not its_turn:
            found.add(f"{name} refused: {reason}")
    return found


def queue(run):
    """The same request, for the same number, due now or refused in three reports running.

    That is 2400 frames.
    """
    for (begin, first), (_, second), (end, third) in zip(run.next, run.next[1:], run.next[2:]):
        for what in sorted(waiting(first) & waiting(second) & waiting(third)):
            # Those lines are long. The progress lines show the money instead, which tells a
            # blocked request from one we cannot pay for
            lines = [sample.line for sample in run.samples if sample.frame in (begin, end)]
            yield Warning(
                "queue", end, f"never started since frame {begin}: {what}", lines or [third]
            )


def dead_target(run):
    """All that one way of winning asks to be destroyed is gone, and the game goes on."""

    def only_destroys_placed_units(way):
        return way and all(
            goal["type"] == "destroy" and isinstance(goal["unit"], int) and goal.get("tiles")
            for goal in way
        )

    plans = run.brief.get("newPlans") or run.brief.get("plans", [])
    ways = [way for way in plans if only_destroys_placed_units(way)]
    for way in ways:
        targets = [(goal["unit"], tile) for goal in way for tile in goal["tiles"]]
        yield from target_gone(run, targets)
        if len(targets) == 1 and len(ways) == 1:
            yield from target_left(run, targets[0][1])


def target_gone(run, targets):
    """By the snapshots, which name the units that are gone."""

    def gone(unit, tile, snapshot):
        return any(
            unit == dead[0] and apart(tile, (dead[1] / TILE, dead[2] / TILE)) <= 4
            for dead in snapshot["gone"]
        )

    for snapshot, line in run.shots:
        if all(gone(unit, tile, snapshot) for unit, tile in targets):
            since = snapshot["frame"]
            break
    else:
        return
    for sample in run.samples:
        if sample.frame >= since + 1200:
            text = f"target {targets[0][1]} dead by frame {since}, no victory"
            yield Warning("dead target", sample.frame, text, [line, sample.line])


def target_left(run, target):
    """For logs without snapshots.

    The army goes looking elsewhere only when it has found the target's place empty.
    """
    aimed = left = None
    for sample in run.samples:
        if sample.goal and apart(sample.goal, target) <= 6:
            aimed, left = sample, None
        elif sample.goal and aimed:
            left = left or sample
        if left and sample.frame - left.frame >= 1200:
            text = (
                f"target {target} no longer a goal since frame {left.frame} (found gone), "
                "no victory"
            )
            yield Warning("dead target", sample.frame, text, [aimed.line, left.line, sample.line])


CHECKS = [
    crashes,
    no_path,
    economy,
    flipping,
    stuck,
    losses,
    party,
    heroes,
    airlift,
    queue,
    dead_target,
]


def warnings(run):
    """The first warning of each kind in order of time, with the last frame at which it held."""
    first, last = {}, {}
    for check in CHECKS:
        for warning in check(run):
            kind = warning.kind
            if kind not in first or warning.frame < first[kind].frame:
                first[kind] = warning
            last[kind] = max(last.get(kind, 0), warning.frame)
    ordered = sorted(first.values(), key=lambda warning: warning.frame)
    return [(warning, last[warning.kind]) for warning in ordered]


def likely(run, found):
    """The earliest trouble still going on at the end; if none is, the last to stop."""
    if not found:
        return "none seen"
    if run.result == "defeat" and any(warning.kind == "hero" for warning, _ in found):
        return PROBLEMS["hero"]
    standing = {"no path", "party"}  # these cannot mend themselves
    for warning, last in found:
        if last >= run.frame - 480 or warning.kind in standing:
            return PROBLEMS[warning.kind]
    latest, _ = max(found, key=lambda entry: entry[1])
    return PROBLEMS[latest.kind]


def games():
    """Names of the runs being played now, or None if Docker does not answer."""
    command = ["docker", "ps", "--format", "{{.Names}}"]
    try:
        done = subprocess.run(command, capture_output=True, text=True, timeout=20)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if done.returncode:
        return None
    return {
        name[len(CONTAINER_PREFIX) :]
        for name in done.stdout.split()
        if name.startswith(CONTAINER_PREFIX)
    }


def result(run, playing):
    return run.result or ("running" if run.name in (playing or ()) else "unfinished")


def jar(path, root=ROOT):
    """Which bot played the run in this folder, if build/ still has its jar.

    director.py keeps build/NAME.jar for the games out/NAME-NUMBER. A question mark says that the
    jar is newer than the log, so that it was built since.
    """
    name = os.path.basename(os.path.abspath(path))
    for tag in (name, name.split("-")[0]):
        file = f"{root}/build/{tag}.jar"
        if os.path.exists(file):
            newer = os.path.getmtime(file) > os.path.getmtime(f"{path}/bot.log")
            with open(file, "rb") as jar_file:
                digest = hashlib.sha256(jar_file.read()).hexdigest()
            return digest[:8] + ("?" if newer else "")
    return "-"


def cut(line, length=150):
    line = re.sub(r"^\d+ \| (\d+:\d\d) \| \w+ \| ", r"\1 ", line.strip())
    return line if len(line) <= length else line[: length - 3] + "..."


def report(run, playing):
    found = warnings(run)
    print(
        f"{run.name}  {run.mission}  {result(run, playing)}  "
        f"last frame {run.frame}  jar {jar(run.path)}"
    )
    if not run.samples:
        print("  no readable CAMPAIGN progress lines (older log, or it never started)")

    first = found[0][0].frame if found else "-"
    but = " (but it won)" if found and run.result == "victory" else ""
    print(f"  first abnormal frame {first}  likely problem: {likely(run, found)}{but}")

    for warning, last in found:
        until = f" (until {last})" if last > warning.frame else ""
        print(f"  {warning.frame:>6} {warning.kind.upper()}: {warning.text}{until}")
        lines = warning.lines[-1:]
        if len(found) <= 6 and len(warning.lines) > 1:
            lines = [warning.lines[0], warning.lines[-1]]
        for line in lines:
            print("           " + cut(line))
    if run.result != "victory" and run.samples:
        print("  at the end: " + cut(run.samples[-1].line, 250))


def table(playing):
    runs = [Run(os.path.dirname(log)) for log in glob.glob(f"{ROOT}/out/*/bot.log")]
    runs.sort(key=lambda run: (run.mission, os.path.getmtime(f"{run.path}/bot.log")))
    print(
        f"{'mission':<20} {'run':<18} {'result':<10} {'frame':>6} {'jar':<9} "
        "first warning (frame) and likely problem"
    )
    for run in runs:
        found = warnings(run)
        if found:
            first = found[0][0]
            trouble = f"{first.kind} ({first.frame}); {likely(run, found)}"
        else:
            trouble = "" if run.samples else "no progress lines"
        print(
            f"{run.mission:<20} {run.name:<18} {result(run, playing):<10} "
            f"{run.frame:>6} {jar(run.path):<9} {trouble}"
        )


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("runs", nargs="*", metavar="RUN_DIR", help="folders such as out/try1")
    return parser.parse_args()


def main():
    args = arguments()
    playing = games()
    if not args.runs:
        table(playing)
    for number, path in enumerate(args.runs):
        if not os.path.exists(f"{path}/bot.log"):
            print(f"{path}: no bot.log")
            continue
        if number:
            print()
        report(Run(path), playing)


if __name__ == "__main__":
    main()
