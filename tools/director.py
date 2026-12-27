#!/usr/bin/env python3
"""Play a mission repeatedly until it is won or the limit of games is reached.

After a loss it looks at what went wrong, goes back to the last moment that was still good, and
tries something else from there: other luck, or an option of plans/options.json that helps against
what went wrong.

A game in progress cannot be saved. But a game with --repeat is the same up to any frame every
time, so a branch is the same seed again: up to a given frame the bot sends what it sent before
(Tape.scala), and from there on it plays with other options or other random numbers (Branch.scala).
Every line is one unbroken game from the mission's real start.
"""

import argparse
import fcntl
import json
import os
import re
import shutil
import subprocess
import sys
import time

import diagnose
from project import ROOT, read_json, read_log, write_json
from results import load
from stop_rule import Watch

STATE = re.compile(r"STATE (\d+) (.*)")
PACE = re.compile(r"CAMPAIGN at \d+ \((\d+) fps")

LINE_EVERY = 240  # frames between two progress lines of the bot

BRANCH_SEED = 1000  # the random numbers of a branch, plus the number of its line

# What units are worth when the bot did not log the strength of our army
PRICE = {
    "Zealot": 2,
    "Dragoon": 3,
    "High Templar": 3,
    "Archon": 6,
    "Dark Templar": 4,
    "Reaver": 6,
    "Scout": 4,
    "Carrier": 8,
    "Arbiter": 6,
    "Corsair": 3,
    "Shuttle": 2,
    "Observer": 1,
}
HERO_PRICE = 6
OTHER_PRICE = 2

# Problems that go with a much weaker army
FIGHTING_PROBLEMS = {"losing fights", "protected hero lost", "small party dying"}

# Used if there is no plans/options.json
FEW_OPTIONS = [
    {
        "name": "marchAt",
        "type": "number",
        "range": [6, 100],
        "default": 50,
        "helps": {
            "losing fights": "more",
            "protected hero lost": "more",
            "silent waiting: army": "less",
        },
        "live": True,
    },
    {
        "name": "neverBelow",
        "type": "number",
        "range": [6, 100],
        "default": 35,
        "helps": {"losing fights": "more", "silent waiting: army": "less"},
        "live": True,
    },
    {
        "name": "cannons",
        "type": "number",
        "range": [0, 6],
        "default": 0,
        "helps": {"losing fights": "more", "protected hero lost": "more"},
        "live": True,
    },
    {
        "name": "waitAtHome",
        "type": "switch",
        "default": False,
        "helps": {"losing fights": "on"},
        "live": True,
    },
]


def states(run):
    """The bot's STATE lines by frame. Each stands for all it can see of the game."""
    with open(f"{run}/bot.log", errors="replace") as log:
        found = (STATE.search(line) for line in log)
        return {int(state[1]): state[2] for state in found if state}


def compare(run_a, run_b):
    """How far two games were the same.

    Returns the last frame at which they were, the first at which they were not, and how many
    frames both have.
    """
    a, b = states(run_a), states(run_b)
    both = sorted(set(a) & set(b))
    apart = next((frame for frame in both if a[frame] != b[frame]), None)
    same = [frame for frame in both if apart is None or frame < apart]
    return max(same, default=0), apart, len(both)


def stop_container(out):
    name = f"pwc-{os.path.basename(out)}"
    subprocess.run(["docker", "stop", "-t", "2", name], capture_output=True)


class Game:
    """One game being played, watched line by line."""

    def __init__(self, search, line, tape=None, beat=None):
        self.out = line["out"]
        self.until = line.get("until")  # the frame at which to stop it
        self.beat = beat  # (frame, how much hope the line it branched from had left there)
        self.watch = Watch(search["mission"])
        self.position = 0  # how far the log has been read, in bytes
        self.why = None  # why it was stopped

        command = [sys.executable, f"{ROOT}/tools/play.py", search["mission"], "--repeat"]
        command += ["--tick", "12", "--seed", str(line["seed"]), "--out", self.out]
        command += ["--limit", str(search["seconds"]), "--by", "director"]
        if line["branches"]:
            command += ["--branches", json.dumps(line["branches"])]
        if search["jar"]:
            command += ["--jar", search["jar"]]
        if search["plan"]:
            command += ["--plan", search["plan"]]
        if tape and tape[1]:
            command += ["--tape", tape[0], str(tape[1])]
        if not search["plan"]:
            command += ["--plans", "/none"]
        with open(f"{self.out}.txt", "w") as output:
            self.process = subprocess.Popen(command, stdout=output, stderr=subprocess.STDOUT)

    def step(self):
        """Read what is new, and stop the game if there is a reason. False once it is over."""
        if os.path.exists(f"{self.out}/bot.log"):
            for line in self.new_lines():
                self.watch.feed(line)
            worse = self.is_worse()
            far_enough = self.until and self.watch.frame >= self.until
            if not self.why and (self.watch.why or worse or far_enough):
                self.stop(self.watch.why or worse or "far enough")
        return self.process.poll() is None

    def new_lines(self):
        """The whole lines written since the last look."""
        with open(f"{self.out}/bot.log", errors="replace") as log:
            log.seek(self.position)
            new = log.read()
        whole = new[: new.rfind("\n") + 1]
        self.position += len(whole.encode("utf8", "replace"))
        return whole.splitlines()

    def is_worse(self):
        """Why this game is no better than the line it branched from, once that had gone wrong."""
        if not self.beat or self.why or self.watch.frame < self.beat[0] + LINE_EVERY:
            return None
        frame, score = self.beat
        self.beat = None  # asked once
        mine = [value for at, value in hope(GameLog(self.out)) if at <= frame]
        if mine and mine[-1] <= score:
            return f"no better at {frame}: {mine[-1]:.0f}, was {score:.0f}"
        return None

    def stop(self, why):
        self.why = why
        stop_container(self.out)


# ---- what is known of a line: how good it was at each moment, and since when it went wrong ----


class GameLog(diagnose.Run):
    """What the log says, with a few things only the director asks for."""

    def __init__(self, path):
        super().__init__(path)
        lines = read_log(f"{path}/bot.log").split("\n")
        self.crossed = [  # the lines that report a goal as reached
            line
            for line in lines
            if re.search(r"CAMPAIGN (finished with|conquered|cleared) ", line)
        ]
        self.strength = {}  # of our army, by frame
        for line in lines:
            if found := re.match(r"(\d+) .*CAMPAIGN strength ours ([\d.]+)", line):
                self.strength[int(found[1])] = float(found[2])

        protected = self.brief.get("protect", [])
        self.vital = [diagnose.HEROES[unit] for unit in protected if unit in diagnose.HEROES]
        self.health = [  # (frame, health and shields of the weakest vital hero)
            entry for line in lines if (entry := self.hero_health(line))
        ]

    def hero_health(self, line):
        frame = re.match(r"(\d+)", line)
        if "CAMPAIGN heroes:" not in line or not frame:
            return None
        points = [
            int(found[1]) + int(found[2])
            for hero in self.vital
            for found in re.finditer(re.escape(hero) + r"s? \S.*? (\d+)\+(\d+)", line)
        ]
        return (int(frame[1]), min(points)) if points else None


def army_worth(sample):
    total = 0
    for unit, count in sample.units.items():
        usual = HERO_PRICE if unit.startswith("Hero") else OTHER_PRICE
        total += count * PRICE.get(unit, usual)
    return total


def progress(log):
    """[(frame, how good)], from what a person would look at.

    That is: goals reached, the enemy's dead, our army, bases, and heroes who must live.
    """
    dead = []  # (frame, what the enemy has lost by then)
    for snapshot, _ in log.shots:
        lost = sum(10 if 106 <= unit[0] <= 175 else 1 for unit in snapshot["gone"])
        dead.append((snapshot["frame"], lost))
    stamps = [re.match(r"(\d+)", line) for line in log.crossed]
    goals = [int(stamp[1]) for stamp in stamps if stamp]

    found = []
    seen = set()  # vital heroes we had in an earlier sample
    for sample in log.samples:
        frame = sample.frame
        heroes_lost = sum(hero in seen and not sample.units[hero] for hero in log.vital)
        seen |= {hero for hero in log.vital if sample.units[hero]}
        score = (
            100 * sum(goal <= frame for goal in goals)
            + max((lost for at, lost in dead if at <= frame), default=0)
            + log.strength.get(frame, army_worth(sample))
            + 5 * sample.bases
            + sample.workers / 2
            - 1000 * heroes_lost
        )
        found.append((frame, score))
    return found


def hope(log):
    """[(frame, how likely this can still be won)].

    That is the army, and the workers and bases that replace it.
    """
    return [
        (
            sample.frame,
            log.strength.get(sample.frame, 3 * diagnose.army(sample))
            + 3 * min(sample.workers, 30)
            + 5 * sample.bases,
        )
        for sample in log.samples
    ]


def went_wrong(log):
    """(the problem, the last moment that was still good).

    That moment is before we got much weaker or, if we never did, before what diagnose.py thinks
    likely began.
    """
    warnings = diagnose.warnings(log)
    problem = diagnose.likely(log, warnings)
    if not log.samples:
        return problem, 0

    # The last hero dies and the game is over before the next report. With an army left, that is
    # the likely reason
    if log.result == "defeat" and log.health and diagnose.army(log.samples[-1]) >= 3:
        full = max(health for _, health in log.health)
        healthy = [frame for frame, health in log.health if health >= 0.8 * full]
        return diagnose.PROBLEMS["hero"], max(healthy, default=0)

    curve = hope(log)
    most = max(value for _, value in curve)
    peak = max(frame for frame, value in curve if value >= 0.9 * most)
    if curve[-1][1] < 0.7 * most:
        return problem if problem in FIGHTING_PROBLEMS else "losing fights", peak

    since = [peak]
    for warning, _ in warnings:
        if diagnose.PROBLEMS[warning.kind] == problem:
            since.append(warning.frame)
            since += [int(frame) for frame in re.findall(r"since frame (\d+)", warning.text)]
    return problem, max(0, min(since))


def fall(line):
    """(frame, how much hope was left) once this line had gone wrong: a third was gone.

    None if it was over before that showed.
    """
    curve = hope(GameLog(line["out"]))
    best = max((value for _, value in curve), default=0)
    for frame, value in curve:
        if frame > line["good_until"] and value < best * 2 / 3:
            return frame, value
    return None


# ---- choosing what to try ----


def options():
    """What may be changed, and which way for each problem."""
    path = f"{ROOT}/plans/options.json"
    return read_json(path) if os.path.exists(path) else FEW_OPTIONS


def moved(option, now, way, far):
    """The value of an option moved the way that helps, `far` steps of it."""
    if way == "on":
        return True
    if way == "off":
        return None
    if way not in ("more", "less"):
        return way

    low, high = option.get("range") or [0, 1000]
    now = option["default"] if now is None else now
    if not isinstance(now, (int, float)):
        now = (low + high) / 2  # the default is worked out by the bot, and it did not say
    whole = isinstance(low, int) and isinstance(high, int)
    step = max((high - low) * 0.15, 1 if whole else 0) * far
    now = max(low, min(high, now + step if way == "more" else now - step))
    return round(now) if whole else round(now, 2)


def ideas(problem, plan, live=True):
    """Changes worth trying against this problem, given the plan in force.

    Each option that helps, then two together, then further. Every other try is only other luck,
    which is an empty change. With `live`, only options that can change during a game.
    """
    helpful = [
        option
        for option in options()
        if problem in (option.get("helps") or {})
        and option["type"] in ("number", "switch")
        and (option.get("live", True) or not live)
    ]

    def one_each(far):
        return [
            {option["name"]: moved(option, plan.get(option["name"]), option["helps"][problem], far)}
            for option in helpful
        ]

    single = one_each(1)
    pairs = [{**first, **second} for first, second in zip(single, single[1:])]
    found = []
    for change in single + pairs + one_each(2):
        found += [change, {}]
    return [
        change
        for change in found or [{}]
        if all(plan.get(name) != value for name, value in change.items())
    ]


def branch(at, number, change):
    """What Branch.scala reads: from which frame on which random numbers and options hold."""
    found = {"at": at, "seed": BRANCH_SEED + number}
    if change:
        found["plan"] = change
    return found


def branches_before(line, frame):
    return [each for each in line["branches"] if each["at"] < frame]


# ---- the search ----


class Search:
    """All lines played for one mission, kept in out/NAME.json.

    A line is a seed and its branches. The first few tries branch from the last good moment of the
    best line, the next few from further back, and so on to the start.
    """

    TRIES_FROM_A_MOMENT = 3
    STEP_BACK = 2400  # frames
    MOMENTS = [0.75, 0.5, 0.25, 0.875, 0.625, 0.375, 0.125, 0]  # of a win, to do it faster

    def __init__(self, name, mission=None, jar=None, seconds=5400, plan=None, first_seed=1):
        self.name = name
        self.file = f"{ROOT}/out/{name}.json"
        self.data = load(self.file) or {
            "mission": mission,
            "jar": jar,
            "seconds": seconds,
            "plan": plan,
            "first": first_seed,
            "lines": [],
        }

    @property
    def lines(self):
        return self.data["lines"]

    def line(self, number):
        return next(line for line in self.lines if line["n"] == number)

    def next_number(self):
        return max((line["n"] for line in self.lines), default=0) + 1

    def won(self):
        return [line for line in self.lines if line["result"] == "victory"]

    def save(self):
        write_json(f"{self.file}.part", self.data, indent=1)
        os.replace(f"{self.file}.part", self.file)

    def plan_after(self, line, branches):
        """The plan in force after these branches, with what the bot chose for itself."""
        plan = dict(read_json(self.data["plan"])) if self.data["plan"] else {}
        chosen = re.finditer(
            r"plan of its own: (\w+) = (-?[\d.]+|true|false)\s*$",
            read_log(f"{line['out']}/bot.log"),
            re.M,
        )
        for choice in chosen:
            plan.setdefault(choice[1], json.loads(choice[2]))
        for each in branches:
            plan.update(each.get("plan", {}))
        return plan

    def judge(self, line, why):
        """Note how a line went that is over. `why` says why it was stopped, if it was."""
        log = GameLog(line["out"])
        line["result"] = log.result or ("stopped" if why in (None, "won elsewhere") else "hopeless")
        # A win that came before the stop took hold is a win
        if line.get("until") and why == "far enough" and log.result != "victory":
            line["result"] = "cut"
        line["frame"] = log.frame
        line["why"] = why
        line["cause"], line["good_until"] = went_wrong(log)

        scores = [score for _, score in progress(log)]
        if line["result"] == "cut":
            scores = scores[-1:]  # what is left, not the best on the way
        if log.result == "victory":
            line["score"] = 1e6 - log.frame / 1000
        else:
            line["score"] = max(scores, default=0)

        paces = PACE.findall(read_log(f"{line['out']}/bot.log"))[1:]
        paces = sorted(int(pace) for pace in paces)
        line["fps"] = paces[len(paces) // 2] if paces else None

    def next_line(self):
        """What to play now: two seeds from the start first, then branches of the best line."""
        number = self.next_number()
        best_of_fight = self.data.pop("on", None)
        if best_of_fight:
            line = self.line(best_of_fight)
            return {
                "seed": line["seed"],
                "branches": line["branches"],
                "from": line["n"],
                "at": line["until"],
                "change": {},
            }

        done = [line for line in self.lines if line["result"] and line["result"] != "cut"]
        if len(self.lines) < 2 or not done:
            seed = number + self.data.get("first", 1) - 1
            return {"seed": seed, "branches": [], "from": None, "at": 0, "change": {}}

        best = max(done, key=lambda line: line["score"])
        tried = [line["change"] for line in self.lines if line["from"] == best["n"]]
        steps_back = (len(tried) // self.TRIES_FROM_A_MOMENT) ** 2
        at = max(0, best["good_until"] - LINE_EVERY - self.STEP_BACK * steps_back)

        kept = branches_before(best, at)
        left = ideas(best["cause"], self.plan_after(best, kept), live=at > 0)
        for change in tried:
            if change in left:
                left.remove(change)
        change = left[0] if left else {}
        return {
            "seed": best["seed"],
            "branches": kept + [branch(at, number, change)],
            "from": best["n"],
            "at": at,
            "change": change,
        }

    def faster_line(self):
        """From some moment of the fastest win: other luck, or marching sooner and with fewer.

        The moments go over the whole game again and again.
        """
        best = max(self.won(), key=lambda line: line["score"])
        number = self.next_number()
        tried = sum(bool(line.get("until")) for line in self.lines)
        moment = self.MOMENTS[tried % len(self.MOMENTS)]
        at = int(best["frame"] * moment) // LINE_EVERY * LINE_EVERY

        kept = branches_before(best, at)
        plan = self.plan_after(best, kept)
        hurry = [change for change in ideas("silent waiting: army", plan) if change]
        change = hurry[tried // 2 % len(hurry)] if tried % 2 and hurry else {}
        return {
            "seed": best["seed"],
            "branches": kept + [branch(at, number, change)],
            "from": best["n"],
            "at": at,
            "until": best["frame"],
            "change": change,
        }

    def fight(self, line_number, begin, end, tries, at_once=2):
        """That line again up to `begin`, then so many ways to `end`.

        They have other luck and what helps in fights, in turn. The best is played on by `win`.
        """
        line = self.line(line_number)
        kept = branches_before(line, begin)
        changes = ideas("losing fights", self.plan_after(line, kept))
        first = self.next_number()
        had = len(self.lines)
        wanted = []
        for index in range(tries):
            change = changes[index // 2 % len(changes)] if index % 2 and changes else {}
            wanted.append(
                {
                    "seed": line["seed"],
                    "from": line_number,
                    "at": begin,
                    "until": end,
                    "change": change,
                    "branches": kept + [branch(begin, first + index, change)],
                }
            )
        self.run(had + tries, 1e9, at_once, wanted=wanted)

        ranked = [line for line in self.lines[had:] if line["result"] in ("cut", "victory")]
        ranked.sort(key=lambda line: -line["score"])
        for each in ranked:
            how = each["change"] or "other luck"
            print(f"  {each['score']:>7.1f} left  line {each['n']}: {how}")
        if ranked and ranked[0]["result"] == "cut":
            self.data["on"] = ranked[0]["n"]
            self.save()

    def run(self, games, minutes, at_once=2, wanted=None, faster=False):
        """Play until the mission is won, or there are so many lines, or the time is up.

        With `wanted` it plays these lines, and with `faster` it goes on after a win.
        """
        began = time.time()
        lock = open(f"{self.file}.lock", "w")  # held until this process ends
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        self.tidy()

        playing = {}  # the number of a line: (line, game)
        until_won = not faster and wanted is None
        while True:
            won = self.won()
            more = (
                not (until_won and won)
                and len(self.lines) < games
                and time.time() - began < 60 * minutes
            )
            if more and len(playing) < at_once:
                if wanted:
                    line = wanted.pop(0)
                else:
                    line = self.faster_line() if faster else self.next_line()
                self.add(line)
                playing[line["n"]] = (line, self.begin(line))
            for number, (line, game) in list(playing.items()):
                if game.step():
                    if until_won and won and not game.why:  # one win is enough
                        game.stop("won elsewhere")
                    continue
                del playing[number]
                self.finish(line, game)
            if not playing and not more:
                break
            time.sleep(2)
        self.show()

    def tidy(self):
        """Forget the lines that were being played when we were stopped. They are played again."""
        for line in self.lines:
            if line["result"] is None:
                shutil.rmtree(line["out"], ignore_errors=True)
        self.data["lines"] = [line for line in self.lines if line["result"]]
        for line in self.lines:  # by the rules of today
            line["cause"], line["good_until"] = went_wrong(GameLog(line["out"]))

    def add(self, line):
        """Give a line its number and folder, and say what it is."""
        number = self.next_number()
        line.update(n=number, result=None)
        line["out"] = f"{ROOT}/out/{self.name}-{number}"
        line["started"] = time.time()
        self.lines.append(line)
        self.save()
        text = f"{number}: seed {line['seed']}"
        if line["from"]:
            text += f", as {line['from']} up to {line['at']}, then "
            text += str(line["change"] or "other luck")
        print(text, flush=True)

    def begin(self, line):
        tape = beat = None
        if line["from"]:
            origin = self.line(line["from"])
            tape = (origin["out"], line["at"])
            beat = None if line.get("until") else fall(origin)
        return Game(self.data, line, tape, beat)

    def finish(self, line, game):
        self.judge(line, game.why)
        line["minutes"] = round((time.time() - line["started"]) / 60, 1)
        self.save()
        print(
            f"{line['n']}: {line['result']} at {line['frame']}, score {line['score']:.0f}, "
            f"{line['cause']}, good until {line['good_until']}, {line['minutes']} min",
            flush=True,
        )

    def show(self):
        """Print every line: where it branched, what was changed, and what came of it."""
        minutes = sum(line.get("minutes") or 0 for line in self.lines)
        print(
            f"{self.name} {self.data['mission']}: {'won' if self.won() else 'not won'} "
            f"in {len(self.lines)} games, {minutes:.0f} game minutes"
        )
        for line in self.lines:
            if line["from"]:
                change = json.dumps(line["change"]) if line["change"] else "other luck"
                origin = f"from {line['from']} at {line['at']}: {change}"
            else:
                origin = f"from the start, seed {line['seed']}"
            print(
                f"  {line['n']:>3} {line['result'] or 'playing':<9} "
                f"{line.get('frame') or 0:>6} score {line.get('score') or 0:>7.0f}  {origin}"
                f"  | {line.get('cause') or ''}, good until {line.get('good_until')}"
            )


# ---- the commands ----


def win(args):
    for mission in args.missions:
        name = args.name or "dir-" + mission.lower().replace("protoss", "p")
        jar = f"{ROOT}/build/{name}.jar"  # its own, as the bot may be built anew meanwhile
        if not os.path.exists(jar):
            shutil.copy(args.jar, jar)
        search = Search(name, mission, jar, args.seconds, args.plan, args.seed)
        search.run(args.games, args.minutes, args.at_once)


def fight(args):
    Search(args.name).fight(args.line, args.begin, args.end, args.games, args.at_once)


def faster(args):
    search = Search(args.name)
    search.run(len(search.lines) + args.games, args.minutes, args.at_once, faster=True)


def show(args):
    for name in args.names:
        Search(name).show()


def same(args):
    last, apart, both = compare(args.run_a, args.run_b)
    print(f"same to {last}, apart at {apart}, {both} frames compared")


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    commands = parser.add_subparsers(dest="command", required=True)

    def add(name, action, text):
        command = commands.add_parser(name, help=text, description=text)
        command.set_defaults(run_command=action)
        return command

    def add_amounts(command, with_time=True):
        command.add_argument("--games", type=int, default=12, help="at most (default 12)")
        if with_time:
            command.add_argument("--minutes", type=float, default=240, help="at most (default 240)")
        command.add_argument(
            "--at-once", type=int, default=2, help="games played at the same time (default 2)"
        )

    command = add("win", win, "play until the first win; the same command goes on where it stopped")
    command.add_argument("missions", metavar="MISSION", nargs="+")
    command.add_argument("--name", help="of the search (default dir-pNN)")
    command.add_argument("--jar", default=f"{ROOT}/bot/target/PurpleWave-1.0.jar")
    command.add_argument(
        "--plan", help="begin with this plan; without it the bot has none, whatever is in plans/"
    )
    command.add_argument("--seconds", type=int, default=5400, help="for one game at most")
    command.add_argument("--seed", type=int, default=1, help="the first seed of a new search")
    add_amounts(command)

    command = add(
        "fight",
        fight,
        "play one hard moment many ways: a line again up to FROM, then on to TO, ranked by what "
        "is left; `win` then plays on from the best",
    )
    command.add_argument("name")
    command.add_argument("line", metavar="LINE", type=int)
    command.add_argument("begin", metavar="FROM", type=int, help="a frame")
    command.add_argument("end", metavar="TO", type=int, help="a frame")
    add_amounts(command, with_time=False)

    command = add(
        "faster",
        faster,
        "try to win a mission sooner that was won: other ways from many moments of the fastest "
        "win, each stopped when it is slower",
    )
    command.add_argument("name")
    add_amounts(command)

    command = add("show", show, "print every line played, and what came of it")
    command.add_argument("names", metavar="NAME", nargs="+")

    command = add("same", same, "say up to which frame two repeatable games were the same")
    command.add_argument("run_a", metavar="RUN_A")
    command.add_argument("run_b", metavar="RUN_B")
    return parser.parse_args()


def main():
    args = arguments()
    args.run_command(args)


if __name__ == "__main__":
    main()
