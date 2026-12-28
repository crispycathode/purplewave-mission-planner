#!/usr/bin/env python3
"""Win each mission once: play a queue of games unattended, reuse what is known, count the results.

A queue plays each of its missions until the first win, at most so many times. A mission that any
version has won before under the same limits is not played at all, and tries that this same version
(see version.py) has lost count towards the most. The same command, or `play NAME` alone, goes on
where a queue stopped. Its games go to out/NAME-pMM[-limits]-NUMBER.

A winning run's folder keeps its bot.jar, plan and replay, for showing it again. Wins count from
out/. Tries are reused only if a queue played them: people stop games that look lost, so the ones
they let finish are not a fair sample. A game that ran out of time or was hopeless counts as a try
not won. Trouble of our own (broken, frozen, interrupted) is no try, and is played again.
"""

import argparse
import fcntl
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import time

import missions
import version
from diagnose import LINE_EVERY
from project import ROOT, container_name, read_json, read_log, write_json
from results import (
    TRIES,
    TROUBLE,
    alive,
    facts,
    first_win,
    limits_name,
    load,
    of_queue,
    print_table,
    print_wins,
    runs,
)
from stop_rule import Watch, rule_for
from version import sha

PLAY = ["python3", f"{ROOT}/tools/play.py"]
JAR = f"{ROOT}/bot/target/PurpleWave-1.0.jar"
QUEUES = f"{ROOT}/build/trials"
FROZEN = f"{ROOT}/build/frozen"

PACE = re.compile(r"CAMPAIGN at \d+ \((\d+) fps")

# What a new queue does if the command does not say
DEFAULTS = {
    "tries": 8,
    "limits": "none",
    "jobs": 2,
    "seconds": "1800",
    "all": False,
    "repeat": False,
    "since": 0,
}
OPTIONS = ("missions", "tries", "limits", "frozen", "jobs", "seconds", "all", "repeat")

# Ends only the bot, by its command line. The container then saves its files
END_BOT = (
    "for p in /proc/[0-9]*; do "
    "case \"$(tr '\\0' ' ' < $p/cmdline 2>/dev/null)\" in timeout*bot.jar*) kill ${p#/proc/};; "
    "esac; done"
)


def say(text):
    print(time.strftime("%H:%M:%S ") + text, flush=True)


def new_run_folder(name):
    """The first of out/NAME1, out/NAME2 and so on that no game has used."""
    number = 1
    while True:
        out = f"{ROOT}/out/{name}{number}"
        if not os.path.exists(out) and not os.path.exists(f"{out}.txt"):
            return out
        number += 1


# ---- the queue ----


def end_game(out, why, kind, rule=None):
    """Stop one of our own games, and note why in its folder."""
    write_json(f"{out}/stopped.json", {"why": why, "kind": kind, "rule": rule})
    record = load(f"{out}/run.json")
    if not record.get("started") and alive(record.get("pid")):
        os.kill(record["pid"], signal.SIGTERM)  # it was still waiting for a place
        return

    name = container_name(out)
    subprocess.run(["docker", "exec", name, "sh", "-c", END_BOT], capture_output=True)
    for _ in range(20):
        time.sleep(1)
        command = ["docker", "ps", "-q", "--filter", f"name=^{name}$"]
        if not subprocess.run(command, capture_output=True, text=True).stdout.strip():
            return
    subprocess.run(["docker", "stop", "-t", "5", name], capture_output=True)


class Game:
    """A game being played, by this process or by an earlier one of the same queue."""

    def __init__(self, group, out, seed, process=None):
        self.group = group
        self.out = out
        self.name = os.path.basename(out)
        self.seed = seed
        self.process = process
        self.watch = Watch(group.mission)
        self.position = 0  # how far the log has been read
        self.half_line = ""
        self.last_frame = -1
        self.last_news = time.time()

    def going(self):
        if self.process:
            return self.process.poll() is None
        return alive(load(f"{self.out}/run.json").get("pid"))

    def look(self):
        """Read what is new in the log.

        Returns the reason to stop this game and its kind, or None if there is none.
        """
        log = f"{self.out}/bot.log"
        if not load(f"{self.out}/run.json").get("started") or not os.path.exists(log):
            self.last_news = time.time()
            return None

        with open(log, errors="replace") as file:
            file.seek(self.position)
            new = file.read()
            self.position = file.tell()
        *lines, self.half_line = (self.half_line + new).split("\n")
        for line in lines:
            self.watch.feed(line)
        ends = ("Game ended in", "CAMPAIGN RESULT", "bot exit")
        if any(end in line for line in lines for end in ends):
            # It is only saving its files now, which takes a while
            self.watch = Watch(self.group.mission)
            self.last_news = time.time() + 600
        if self.watch.frame != self.last_frame:
            self.last_frame = self.watch.frame
            self.last_news = max(self.last_news, time.time())

        if self.watch.why:
            return self.watch.why, "hopeless"
        patience = self.watch.rule["frozen"]
        if time.time() - self.last_news > patience:
            return f"no progress line for {patience} s after frame {self.watch.frame}", "frozen"
        return None


class Group:
    """One mission under one set of limits, in one version."""

    def __init__(self, queue_name, settings, number, limits):
        self.queue_name = queue_name
        self.mission = missions.full(number)
        self.most_tries = int(settings["tries"])
        self.every_try = settings["all"]
        self.since = settings["since"]
        self.win = None

        self.limits_sha = sha(read_json(limits)) if limits else None
        self.tag = f"{queue_name}-{missions.tag(self.mission)}"
        self.title = self.mission
        if limits:
            name = limits_name(True, limits)
            self.tag += f"-{name}"
            self.title += f" {name}"

        self.command = self.play_command(settings, number, limits)
        done = subprocess.run([*self.command, "--key"], check=True, capture_output=True, text=True)
        self.key = done.stdout.strip()

    def play_command(self, settings, number, limits):
        frozen = f"{FROZEN}/{settings['frozen']}"
        commit = load(f"{frozen}/about.json").get("commit")
        seconds = seconds_for(settings["seconds"], number)
        command = [*PLAY, self.mission, "--limit", seconds]
        command += ["--jar", f"{frozen}/bot.jar", "--plans", f"{frozen}/plans"]
        if limits:
            command += ["--limits", limits]
        if commit:
            command += ["--jar-commit", commit]
        if settings["repeat"]:
            command.append("--repeat")
        return command

    def known(self, kinds=TRIES):
        """The games that queues have played with this version and that ended in these ways."""
        found = []
        for run in runs():
            record = load(f"{run}/run.json")
            if (record.get("family") or record.get("key")) != self.key or not record.get("by"):
                continue
            if (record.get("started") or 0) < self.since:
                continue
            game = facts(run)
            if game["result"] not in kinds:
                continue
            # What was hopeless by another rule may not be so by this one
            if game["result"] == "hopeless" and game.get("rule") != rule_for(self.mission):
                continue
            found.append(game)
        return found

    def is_won(self):
        """Won already, whoever did it, unless every try is wanted.

        Asked before each game, as other queues play too. --force asks what this version can do.
        """
        if not self.every_try and not self.win:
            only = self.key if self.since else None
            self.win = first_win(self.mission, self.limits_sha, self.since, only)
        return bool(self.win)

    def missing(self, playing):
        """How many more games may start now, with so many being played."""
        if self.is_won():
            return 0
        # Trouble of our own is no try, but after too much of it the mission is given up
        failed = [game for game in self.known(TROUBLE) if game["by"] == self.queue_name]
        if sum(game["result"] != "interrupted" for game in failed) > self.most_tries:
            return 0
        return max(0, self.most_tries - len(self.known()) - playing)

    def begin(self, games):
        """Start a game with the first seed not used yet."""
        used = {game["seed"] for game in self.known((*TRIES, "running"))}
        used |= {game.seed for game in games if game.group is self}
        seed = next(number for number in range(1, 9999) if number not in used)
        out = new_run_folder(f"{self.tag}-")
        options = ["--out", out, "--seed", str(seed), "--by", self.queue_name]
        with open(f"{out}.txt", "w") as output:
            # In a session of its own it outlives us, and is found again
            process = subprocess.Popen(
                [*self.command, *options],
                stdout=output,
                stderr=subprocess.STDOUT,
                start_new_session=True,
            )
        say(f"{os.path.basename(out)} begins, seed {seed}")
        return Game(self, out, seed, process)


def seconds_for(text, number):
    """The time limit of a mission from "1800" or "1800,7=2400"."""
    usual = "1800"
    parts = text.split(",")
    for part in reversed(parts):
        if "=" not in part:
            usual = part
    return dict(part.split("=") for part in parts if "=" in part).get(number, usual)


class Queue:
    """The games of one `play` command, some of them at the same time."""

    def __init__(self, name, settings):
        self.name = name
        self.jobs = int(settings["jobs"])
        self.stop_file = f"{QUEUES}/{name}.stop"
        self.playing = []
        self.groups = [
            Group(name, settings, number, None if limits == "none" else os.path.abspath(limits))
            for number in str(settings["missions"]).split(",")
            for limits in settings["limits"].split(",")
        ]

    def stopping(self):
        return os.path.exists(self.stop_file)

    def count(self, group):
        return sum(game.group is group for game in self.playing)

    def take_stock(self):
        """Say what is known already, and find the games an earlier process has left running."""
        reused = 0
        for group in self.groups:
            tries = group.known()
            reused += len(tries)
            for game in group.known(("running",)):
                if game["by"] == self.name:
                    self.playing.append(Game(group, game["dir"], game["seed"]))
                    say(f"{game['name']} is still being played")
            if group.is_won():
                win = group.win
                say(
                    f"{group.title}: won already by {win['name']}, version {win['version']}, "
                    f"frame {win['frame']}. No game needed"
                )
            else:
                won = sum(game["result"] == "victory" for game in tries)
                say(
                    f"{group.title} version {group.key}: {len(tries)} tries known ({won} won), "
                    f"at most {group.missing(0)} to play"
                )
        say(f"{reused} tries come from the cache")

    def play(self):
        while True:
            self.begin_games()
            if not self.playing:
                break
            time.sleep(3)
            for game in list(self.playing):
                if game.going():
                    self.look_at(game)
                else:
                    self.playing.remove(game)
                    self.finish(game)
        say("stopped" if self.stopping() else "done")

    def begin_games(self):
        while len(self.playing) < self.jobs and not self.stopping():
            for group in self.groups:
                if group.missing(self.count(group)):
                    self.playing.append(group.begin(self.playing))
                    time.sleep(4)
                    break
            else:
                return

    def stop_now(self):
        if not self.stopping():
            return False
        with open(self.stop_file) as file:
            return "now" in file.read()

    def look_at(self, game):
        """Stop a running game if it is hopeless or no longer needed."""
        reason = game.look()
        if self.stop_now():
            end_game(game.out, "the queue was stopped", "interrupted")
        elif game.group.win:
            say(f"{game.name} is not needed any more")
            end_game(game.out, "another try won", "interrupted")
        elif reason:
            why, kind = reason
            say(f"{game.name} is {kind}: {why}")
            end_game(game.out, why, kind, rule_for(game.group.mission))

    def finish(self, game):
        """Say how a game ended, and how its mission stands."""
        if not os.path.isdir(game.out):
            say(f"{game.name} did not start: see {game.out}.txt. Stopping")
            request_stop(self.name)
            return
        group = game.group
        found = facts(game.out)
        say(
            f"{found['name']} {found['result']} at frame {found['frame'] or 0}, "
            f"{found['fps'][0] or '?'} fps"
        )
        if group.is_won() and group.win["name"] == found["name"]:
            say(
                f"== {group.title} WON by {found['name']}, version {found['version']}, "
                f"kept in {found['dir']}"
            )
        elif not self.count(group) and not group.missing(0) and not group.win:
            tries = group.known()
            won = sum(each["result"] == "victory" for each in tries)
            say(f"== {group.title}: won {won} of {len(tries)}")


def request_stop(name, now=False):
    with open(f"{QUEUES}/{name}.stop", "w") as file:
        file.write("now" if now else "after")


# ---- the commands ----


def freeze(args):
    folder = f"{FROZEN}/{args.name}"
    os.makedirs(folder)
    shutil.copy(args.jar, f"{folder}/bot.jar")
    shutil.copytree(args.plans, f"{folder}/plans")
    about = {
        "code": version.code(f"{folder}/bot.jar"),
        "commit": args.commit,
        "at": time.time(),
    }
    write_json(f"{folder}/about.json", about)
    print(folder, json.dumps(about))


def play(args):
    os.makedirs(QUEUES, exist_ok=True)
    lock = open(f"{QUEUES}/{args.name}.lock", "w")  # held until this process ends
    try:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError:
        sys.exit(f"{args.name} is already being played")

    file = f"{QUEUES}/{args.name}.json"
    settings = {**DEFAULTS, **load(file)}
    for option in OPTIONS:
        if getattr(args, option) is not None:
            settings[option] = getattr(args, option)
    if args.force:
        settings["since"] = time.time()
    if not settings.get("missions") or not settings.get("frozen"):
        sys.exit("a new queue needs --missions and --frozen")

    queue = Queue(args.name, settings)
    write_json(file, settings, indent=1)
    if queue.stopping():
        os.remove(queue.stop_file)
    queue.take_stock()
    queue.play()
    print_table(None, args.name, fixtures=True)


def stop(args):
    request_stop(args.name, args.now)


def wins(args):
    print_wins(args.folders)


def table(args):
    print_table(args.folders, args.name, args.runs, args.fixtures)


def states(run):
    """The bot's STATE lines, one a second. Each stands for all it can see of the game."""
    return dict(re.findall(r"STATE (\d+) (\d+ units \w+)", read_log(f"{run}/bot.log")))


def replay(args):
    """Play a repeatable game again with its own bot, plan and seed."""
    run = os.path.abspath(args.run)
    before = facts(run)
    settings = load(f"{run}/read/campaign.json")
    parts = before.get("parts", {})
    if not parts.get("repeat"):
        sys.exit(f"{before['name']} was not played with --repeat")
    if not os.path.exists(f"{run}/bot.jar"):
        sys.exit(f"{before['name']} did not keep its bot: only wins do")

    out = new_run_folder(f"{before['name']}-again")
    made = f"{ROOT}/build/replay/{os.path.basename(out)}"
    os.makedirs(f"{made}/none")
    seed, step, *_ = parts["repeat"]
    command = [*PLAY, settings["mission"], "--out", out, "--jar", f"{run}/bot.jar"]
    command += ["--seed", str(seed), "--step", str(step), "--repeat"]
    command += ["--limit", str(parts["seconds"]), "--by", "replay"]
    for name in ("plan", "limits"):
        if settings.get(name):
            write_json(f"{made}/{name}.json", settings[name])
            command += [f"--{name}", f"{made}/{name}.json"]
    command += ["--plans", f"{made}/none"]
    with open(f"{out}.txt", "w") as output:
        subprocess.run(command, stdout=output, stderr=subprocess.STDOUT)
    if not os.path.isdir(out):
        sys.exit(f"it did not start: see {out}.txt")

    after = facts(out)
    changed = [name for name in parts if parts[name] != after["parts"].get(name)]
    if changed:
        print("not the same test: changed since are " + ", ".join(changed))
    sys.exit(0 if compare(before, after) else 1)


def compare(before, after):
    """Say whether two games were the same, and return it."""
    states_before, states_after = states(before["dir"]), states(after["dir"])
    both = [frame for frame in states_before if frame in states_after]
    apart = next((frame for frame in both if states_before[frame] != states_after[frame]), None)
    same_end = (before["result"], before["frame"]) == (after["result"], after["frame"])
    same = bool(apart is None and both and same_end)
    if same:
        verdict = "THE SAME GAME"
    elif apart:
        verdict = f"DIFFERENT, first at frame {apart}"
    else:
        verdict = "the same as far as both went"
    print(
        f"{before['name']} {before['result']} at frame {before['frame']}; "
        f"again {after['result']} at frame {after['frame']}: {verdict}, "
        f"{len(both)} states compared  {after['dir']}"
    )
    return same


def cut_by_rule(run, mission):
    """How the rule judges the log of an old game.

    Returns what watched it, the frame at which the rule would have cut the game (or None), and the
    longest time for one progress line, in seconds.
    """
    watch = Watch(mission)
    cut_at = None
    line_seconds = 0
    with open(f"{run}/bot.log", errors="replace") as log:
        for line in log:
            pace = PACE.search(line)
            if pace and "CAMPAIGN at 0 " not in line:
                line_seconds = max(line_seconds, LINE_EVERY / max(1, int(pace[1])))
            watch.feed(line)
            if watch.why and cut_at is None:
                cut_at = watch.frame
    return watch, cut_at, line_seconds


def try_rule(args):
    """Say where the rule would have cut each old game. The exit code says if it cut a win.

    Old logs do not show how long a game was frozen, so the time for one progress line stands in
    for that.
    """
    games = won = saved = played = 0
    slowest = [0]  # of the winners, in seconds for one progress line
    wins_cut = []
    for run in runs(args.folders):
        game = facts(run)
        watch, cut_at, line_seconds = cut_by_rule(run, game["mission"])
        played += watch.frame
        is_win = game["result"] == "victory"
        if is_win:
            won += 1
            slowest.append(line_seconds)
        if cut_at is None and line_seconds <= watch.rule["frozen"]:
            continue
        games += 1
        saved += watch.frame - (watch.frame if cut_at is None else cut_at)
        if is_win:
            wins_cut.append(game["name"])
        why = watch.why or f"{line_seconds:.0f} s for one progress line"
        print(
            f"{game['mission']:<18} {game['name']:<14} {game['result']:<11} "
            f"ran to {watch.frame:>6}, cut at {cut_at}: {why}"
        )
    print(
        f"{games} games cut, {saved / 1440:.0f} of {played / 1440:.0f} game minutes saved. "
        f"Won games: {won}, cut: {len(wins_cut)} {wins_cut}. "
        f"Slowest progress line of a winner: {max(slowest):.0f} s"
    )
    sys.exit(1 if wins_cut else 0)


def backfill(args):
    """Add the version key to games whose run.json lacks it.

    Only if nothing they depend on is newer than the game.
    """
    for run in runs():
        record = load(f"{run}/run.json")
        if not of_queue(os.path.basename(run), args.name):
            continue
        if not record.get("ended") or record.get("by"):
            continue
        if not record.get("key"):
            inputs = [missions.map_file(record["mission"]), f"{ROOT}/game/run.sh"]
            changed = any(os.path.getmtime(file) > record["started"] for file in inputs)
            with open(args.jar, "rb") as file:
                is_that_jar = version.sha(file.read()) == record["jar_sha"]
            if changed or not is_that_jar:
                print(run, "version not certain, left alone")
                continue
            record["parts"] = version.parts(
                load(f"{run}/read/campaign.json"),
                args.jar,
                record["limit_seconds"],
                config=load(f"{run}/read/PurpleWave.config.json"),
            )
            record["key"] = version.key(record["parts"])
        record["by"] = args.name
        write_json(f"{run}/run.json", record, indent=1)
        print(os.path.basename(run), record["key"], record["result"])


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    commands = parser.add_subparsers(dest="command", required=True)

    def add(name, action, text):
        command = commands.add_parser(name, help=text, description=text)
        command.set_defaults(run_command=action)
        return command

    def add_folders(command):
        command.add_argument(
            "folders", metavar="OUT_DIR", nargs="*", help="look here instead of in out/"
        )

    command = add("freeze", freeze, "keep a jar and its plans in build/frozen/NAME")
    command.add_argument("name")
    command.add_argument("--jar", default=JAR)
    command.add_argument("--plans", default=f"{ROOT}/plans", help="a folder of plan files")
    command.add_argument("--commit", help="the commit the jar was built from, if known")

    command = add("play", play, "play a queue until each mission is won")
    command.add_argument("name", help="of the queue")
    command.add_argument(
        "--missions",
        help="names such as Zerg01, or numbers for Protoss missions, such as 4,6",
    )
    command.add_argument("--frozen", help="the name given to freeze")
    command.add_argument("--tries", help="for each mission at most (default 8)")
    command.add_argument(
        "--limits", help="files of unit limits, such as none,limits/zealots-only.json"
    )
    command.add_argument("--jobs", help="games at the same time (default 2)")
    command.add_argument(
        "--seconds", help="for a game at most, such as 1800 or 1800,7=2400 (default 1800)"
    )
    command.add_argument(
        "--all",
        action="store_const",
        const=True,
        help="play every try, for a win rate; only this version's results count",
    )
    command.add_argument(
        "--repeat",
        action="store_const",
        const=True,
        help="a seed gives one and the same game, so each seed is played once, "
        "and a win can be had again with the command replay",
    )
    command.add_argument("--force", action="store_true", help="reuse nothing older")

    command = add("stop", stop, "start no more games in a queue")
    command.add_argument("name")
    command.add_argument(
        "--now",
        action="store_true",
        help="stop the games being played too, which then do not count",
    )

    add_folders(add("wins", wins, "the missions won: when, and by which run and version"))

    command = add("table", table, "results by mission, limits and version, newest version first")
    command.add_argument("--name", help="only the games of this queue")
    command.add_argument("--runs", action="store_true", help="add a line for every game")
    command.add_argument("--fixtures", action="store_true", help="include games on fixtures")
    add_folders(command)

    command = add(
        "replay", replay, "play a game of --repeat again, and say whether it was the same"
    )
    command.add_argument("run", metavar="RUN_DIR")

    add_folders(add("rule", try_rule, "try the rule that stops hopeless games on every old log"))

    command = add("backfill", backfill, "give the games of a queue the version key they lack")
    command.add_argument("name", help="of the queue")
    command.add_argument("jar", help="which they were played with")
    return parser.parse_args()


def main():
    args = arguments()
    args.run_command(args)


if __name__ == "__main__":
    main()
