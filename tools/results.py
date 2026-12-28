"""What is known of the games in the out/ folders: how each ended, who won, and tables of it.

trials.py decides with it what still has to be played, and prints it.
"""

import collections
import glob
import math
import os
import re
import statistics
import time

import diagnose
import missions
import version
from project import ROOT, read_json, read_log
from version import sha

TRIES = ("victory", "defeat", "timeout", "hopeless")
TROUBLE = ("broken", "frozen", "interrupted", "unfinished")  # no fault of the bot, so no tries

# Frames a second. Below this the bot, which thinks against the clock, has surely skipped some of
# its thinking
SLOW = 20


def runs(folders=None):
    """The run folders in these out/ folders (default: our own), oldest first."""
    found = {
        os.path.dirname(log)
        for folder in folders or [f"{ROOT}/out"]
        for log in glob.glob(f"{folder}/*/bot.log")
    }
    return sorted(found, key=lambda run: os.path.getmtime(f"{run}/bot.log"))


def load(path):
    """What a JSON file holds, or nothing if there is none, or only half of one."""
    try:
        return read_json(path)
    except (OSError, ValueError):
        return {}


def log_end(run, size):
    """The last bytes of a log, which are read quickly however long it is."""
    path = f"{run}/bot.log"
    with open(path, "rb") as file:
        file.seek(max(0, os.path.getsize(path) - size))
        return file.read()


def of_queue(run, name):
    """Whether this run folder is one of this queue's: NAME-p05-..., NAME-Zerg01-... and so on."""
    return bool(re.match(rf"{re.escape(name)}-(p\d|({'|'.join(missions.NAMES)})-)", run))


# ---- one game ----


def limits_name(limits, path=None):
    """A name for a set of limits: the file that holds it, or a hash."""
    if not limits:
        return "none"
    if path:
        return os.path.basename(path).rsplit(".", 1)[0]
    for file in sorted(glob.glob(f"{ROOT}/limits/*.json")):
        if load(file) == limits:
            return os.path.basename(file)[: -len(".json")]
    return sha(limits)[:6]


def alive(pid):
    """Whether this process is still a play.py."""
    try:
        with open(f"/proc/{pid}/cmdline", "rb") as file:
            return b"play.py" in file.read()
    except OSError:
        return False


def facts(run):
    """What run.json says of a game, with its name, limits, version and result worked out.

    For runs without run.json, the same as far as the folder tells.
    """
    found = load(f"{run}/run.json")
    has_record = bool(found)
    settings = load(f"{run}/read/campaign.json")
    try:
        log = read_log(f"{run}/bot.log")
    except OSError:
        log = ""

    limits = settings.get("limits")
    found.setdefault("mission", settings.get("mission", "?"))
    found["name"] = os.path.basename(run)
    found["dir"] = run
    found["limits_name"] = limits_name(limits, found.get("limits"))
    found["limits_sha"] = sha(limits) if limits else None
    found["played"] = os.path.getmtime(f"{run}/bot.log") if log else 0
    if not found.get("fps"):
        found["fps"] = version.pace(log)

    if has_record:
        add_result(found, load(f"{run}/stopped.json"))
    else:
        add_result_from_log(found, log, settings)
    return found


def add_result(found, stopped):
    jar = "jar " + found.get("jar_sha", "-")[:8]
    found["version"] = found.get("family") or found.get("key") or jar
    if not found.get("ended"):
        found["result"] = "running" if alive(found.get("pid")) else "interrupted"
    if found["result"] == "unfinished":
        # Without an exit code the container was killed
        found["result"] = "interrupted" if found.get("exit") is None else "broken"
    if stopped and found["result"] not in ("victory", "defeat"):
        found["result"] = stopped["kind"]
        found["why"] = stopped["why"]
        found["rule"] = stopped.get("rule")


def add_result_from_log(found, log, settings):
    run = found["dir"]
    found["version"] = "-"
    if log:
        home = os.path.dirname(os.path.dirname(run))  # the copy of the project that played it
        found["version"] = f"jar {diagnose.jar(run, home)}"
        if settings.get("plan"):
            found["version"] += f" plan {sha(settings['plan'])[:4]}"

    ended = diagnose.ENDED.search(log)
    exit_line = re.search(r"bot exit (\d+)", log)
    if ended:
        found["result"] = ended[1] or ended[2]
    elif exit_line and exit_line[1] == "124":
        found["result"] = "timeout"
    else:
        found["result"] = "unfinished"

    config = f"{run}/read/PurpleWave.config.json"  # written just before the game began
    if os.path.exists(config) and log:
        found["started"] = os.path.getmtime(config)
        found["ended"] = found["played"]
    frames = re.findall(r"CAMPAIGN (?:at|RESULT \S+ \w+ frame) (\d+)", log)
    found["frame"] = max(map(int, frames), default=0)


# ---- wins ----


def first_win(mission, limits_sha, since=0, version=None):
    """The first win of this mission under these limits, by any version or only by this one."""
    for run in runs():
        if os.path.getmtime(f"{run}/bot.log") < since:
            continue
        if load(f"{run}/read/campaign.json").get("mission") != mission:
            continue
        end = log_end(run, 200000)
        if b"Game ended in victory" not in end:
            if b"RESULT " + mission.encode() + b" victory" not in end:
                continue
        found = facts(run)
        if (
            found["limits_sha"] == limits_sha
            and version in (None, found["version"])
            and (found.get("started") or found["played"]) >= since
        ):
            return found
    return None


def print_wins(folders=None):
    """One line for each mission and set of limits that was won.

    Wins that director.py found by its search are listed apart.
    """
    won = collections.defaultdict(list)
    seen = set()
    for run in runs(folders):
        end = hash(log_end(run, 50000))
        if end in seen:
            continue  # a copy of a run is still one win
        seen.add(end)
        found = facts(run)
        if found["result"] != "victory" or "-" in found["mission"]:
            continue
        limits = found["limits_name"]
        if found.get("by") == "director":
            limits += ", director"
        won[found["mission"], limits].append(found)

    for (mission, limits), wins in sorted(won.items()):
        latest = wins[-1]
        when = time.strftime("%d %b %H:%M", time.localtime(latest["played"]))
        text = (
            f"{mission} {limits:<14} {len(wins)} wins; latest {latest['name']}, "
            f"frame {latest['frame']}, {when}, version {latest['version']}"
        )
        if latest.get("jar_commit"):
            text += f", commit {latest['jar_commit']}"
        if os.path.exists(f"{latest['dir']}/bot.jar"):
            text += ", bot kept"
        print(f"{text}  {latest['dir']}")


# ---- the table ----


def likely_range(won, tries, z=1.96):
    """The range that holds the true rate with 95% certainty (Wilson)."""
    rate = won / tries
    scale = 1 + z * z / tries
    middle = (rate + z * z / 2 / tries) / scale
    half = z * math.sqrt(rate * (1 - rate) / tries + z * z / 4 / tries / tries) / scale
    return max(0, middle - half), min(1, middle + half)


def steadiness(won, tries):
    """Whether one version gives one result. A win and a loss prove that it does not."""
    if 0 < won < tries:
        return "flaky"
    if tries < 4:
        return "too few"
    return "always won" if won else "never won"


def signs(game):
    """What can be said of how one game went, to compare losses with wins."""
    run = diagnose.Run(game["dir"])
    found = set()
    for warning, _ in diagnose.warnings(run):
        is_hero = warning.kind == "hero"
        found.add(warning.text if is_hero else diagnose.PROBLEMS[warning.kind])
    if run.samples:
        last = run.samples[-1]
        status = re.sub(r"\d+", "N", last.status.replace("MissionPlanner", "")).strip()
        found.add(f"last status: {status[:40]}")
        most = max(diagnose.army(sample) for sample in run.samples)
        if most >= 8 and diagnose.army(last) <= most / 3:
            found.add("army mostly gone at the end")
        if most >= 8 and diagnose.army(last) >= most * 0.8:
            found.add("army whole at the end")
    if game["fps"][0] and game["fps"][0] < SLOW:
        found.add("slow machine")
    return found


def in_common(lost, won):
    """What most losses share and most wins lack, in words."""
    losses = [signs(game) for game in lost]
    wins = [signs(game) for game in won]

    def count(sign, games):
        return sum(sign in game for game in games)

    def share(sign, games):
        return count(sign, games) / max(1, len(games))

    telling = [
        sign
        for sign in set().union(*losses)
        if share(sign, losses) >= 0.6 and share(sign, wins) <= 0.5
    ]
    telling.sort(key=lambda sign: (share(sign, wins), -share(sign, losses), sign))
    texts = [
        f"{sign} ({count(sign, losses)}/{len(losses)} losses, {count(sign, wins)}/{len(wins)} wins)"
        for sign in telling[:4]
    ]

    frames = sorted(game["frame"] or 0 for game in lost)
    ended = f"at frame {frames[0]}"
    if frames[-1] != frames[0]:
        ended += f" to {frames[-1]}"
    return f"{ended}; {'; '.join(texts) or 'nothing in common that wins lack'}"


def median(values):
    return statistics.median(values) if values else 0


def print_table(folders=None, name=None, each=False, fixtures=False):
    """Results by mission, limits and version, the newest version first.

    `name` leaves only the games of that queue, `each` adds a line for every game, and `fixtures`
    includes the games on fixtures.
    """
    versions = collections.defaultdict(lambda: collections.defaultdict(list))
    for run in runs(folders):
        if name and not of_queue(os.path.basename(run), name):
            continue
        game = facts(run)
        if "-" not in game["mission"] or fixtures:
            versions[game["mission"], game["limits_name"]][game["version"]].append(game)

    print(
        f"{'mission':<11} {'limits':<12} {'version':<23} {'won':<9} {'95% range':>9} {'':<10} "
        f"{'frames':>6} {'min':>5} {'fps':>3}  not won | trouble of our own"
    )
    for (mission, limits), games_of in sorted(versions.items()):
        newest_first = sorted(
            games_of,
            key=lambda name: (max(game["played"] for game in games_of[name]), name),
            reverse=True,
        )
        for name_of_version in newest_first:
            games = games_of[name_of_version]
            mark = "*" if name_of_version == newest_first[0] else ""
            print_version(mission, limits, name_of_version[:22] + mark, games)
            if each:
                for game in games:
                    print_game(game)
    print("* newest version of that mission. Versions are never added up.")


def print_version(mission, limits, title, games):
    tries = [game for game in games if game["result"] in TRIES]
    won = [game for game in tries if game["result"] == "victory"]
    lost = [game for game in tries if game["result"] != "victory"]
    low, high = likely_range(len(won), len(tries)) if tries else (0, 1)

    minutes = [
        (game["ended"] - game["started"]) / 60
        for game in tries
        if game.get("started") and game.get("ended")
    ]
    row = [
        f"{mission:<11}",
        f"{limits[:12]:<12}",
        f"{title:<23}",
        f"{f'{len(won)} of {len(tries)}':<9}",
        f"{f'{low:.0%}-{high:.0%}':>9}",
        f"{steadiness(len(won), len(tries)):<10}",
        f"{median([game['frame'] or 0 for game in tries]):>6.0f}",
        f"{median(minutes):>5.1f}",
        f"{median([game['fps'][0] for game in tries if game['fps'][0]]):>3.0f}",
    ]

    troubled = [game for game in games if game["result"] in TROUBLE]
    playing = sum(game["result"] == "running" for game in games)
    ends = count_results(lost)
    if troubled:
        ends += f" | {count_results(troubled)}"
    if playing:
        ends += f" | {playing} being played"
    print(f"{' '.join(row)}  {ends}")
    if lost and (won or len(tries) >= 3):
        print(f"            losses {in_common(lost, won)}")


def count_results(games):
    counts = collections.Counter(game["result"] for game in games)
    return ", ".join(f"{count} {result}" for result, count in counts.items())


def print_game(game):
    print(
        f"    {game['name']:<20} seed {game.get('seed', '?'):<3} {game['result']:<11} "
        f"frame {game['frame'] or 0:>6}  fps {game['fps'][0] or '?'}  {game.get('why', '')}"
    )
