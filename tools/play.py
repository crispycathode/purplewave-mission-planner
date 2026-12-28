#!/usr/bin/env python3
"""Play one campaign mission in Docker and record what happened.

MISSION is the name of a map in private/maps, such as Protoss01 or Zerg01; the bot plays the race
of its campaign. The result (run.json), the video, the logs and, once a game has ended, the replay
go to out/<time>-MISSION/, or to the new folder named by --out.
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

import missions
import version
from project import PRIVATE, ROOT, container_name, read_json, write_json

# Several games may share one machine. Each holds a lock on one of these files while it runs.
PLACES = "/tmp/pw-games"
PLACE_COUNT = 6  # unless the environment variable PW_MAX_GAMES gives another number

STARTS = 3  # how often a game that never shows its first frame is tried
SILENCE = 150  # seconds without a new line in the log before such a game is given up


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("mission")
    parser.add_argument("--out", help="a new folder for the results")
    parser.add_argument("--by", help="the queue that plays this game")
    parser.add_argument(
        "--key",
        action="store_true",
        help="only print which version this would play, whatever the seed",
    )

    game = parser.add_argument_group("the game")
    game.add_argument("--seed", default="1")
    game.add_argument("--limit", default="900", help="seconds before the game is stopped")
    game.add_argument(
        "--speed",
        default="12",
        help="ms per frame; script waits count this per frame, so 0 stretches them",
    )
    game.add_argument(
        "--frameskip", type=int, default=8, help="draw every Nth frame; 1 for smooth video"
    )
    game.add_argument(
        "--async",
        dest="sync",
        action="store_false",
        help="let the game run on while the bot thinks",
    )

    film = parser.add_argument_group("a film of it")
    film.add_argument(
        "--film",
        action="store_true",
        help="film.mp4 has one picture for every frame of the game, picture N being frame N "
        "(game/film.c); kept if the game is won",
    )
    film.add_argument(
        "--sound",
        action="store_true",
        help="with --film and --speed 42: also record what the game plays (sound.flac)",
    )

    bot = parser.add_argument_group("the bot")
    bot.add_argument("--jar", default=f"{ROOT}/bot/target/PurpleWave-1.0.jar")
    bot.add_argument("--jar-commit", help="the commit the jar was built from, if known")
    bot.add_argument("--limits", help="a file of unit limits, see limits/")
    bot.add_argument(
        "--plans", default=f"{ROOT}/plans", help="folder of plan files, if not the current ones"
    )
    bot.add_argument("--plan", help="this plan file, instead of the mission's own in --plans")

    repeat = parser.add_argument_group("the same game again")
    repeat.add_argument(
        "--repeat",
        action="store_true",
        help="the same seed gives the same game, at some cost in speed",
    )
    repeat.add_argument(
        "--step",
        default="100000",
        help="with --repeat: nanoseconds the bot's clock moves at each look; "
        "less makes the bot think more and the game slower",
    )
    repeat.add_argument(
        "--tick",
        default="1",
        help="with --repeat: milliseconds the game's clock moves at each look (game/tick.c)",
    )
    repeat.add_argument(
        "--tape",
        nargs=2,
        metavar=("RUN", "FRAME"),
        help="send what the bot of that game sent, up to that frame, "
        "without its thinking (Tape.scala)",
    )
    repeat.add_argument("--branches", help="JSON: changes from given frames on (Branch.scala)")
    args = parser.parse_args()
    if args.sound and not (args.film and int(args.speed) >= 40):
        parser.error(
            "--sound goes with --film and --speed 42: "
            "the sound of a faster game does not fit its pictures"
        )
    if args.film:
        args.frameskip = 1  # what is not drawn cannot be filmed
    return args


def check_unit_names(plan):
    """Stop if the plan's orders name no real unit: the bot would give no command at all."""
    with open(f"{ROOT}/bot/3rdparty/jbwapi/src/main/java/bwapi/UnitType.java") as file:
        known = set(re.findall(r"\b([A-Z]\w+)\(\d+\)", file.read()))
    wrong = [
        unit
        for order in (plan or {}).get("orders", [])
        for unit in [*order["who"], *([order["target"]] if order.get("target") else [])]
        if unit not in known
    ]
    if wrong:
        sys.exit(f"the plan names units that do not exist: {wrong}")


def campaign_settings(args):
    """What the bot is told about this game. It reads this as campaign.json."""
    make_brief = ["python3", f"{ROOT}/tools/maps/brief.py", args.mission]
    subprocess.run(make_brief, check=True, stdout=subprocess.DEVNULL)

    # A fixture such as Protoss08-mid uses the plan of its mission
    plan_file = args.plan or f"{args.plans}/{missions.base(args.mission)}.json"
    has_plan = args.plan or os.path.exists(plan_file)

    brief = read_json(f"{PRIVATE}/briefs/{args.mission}.json")
    plan = read_json(plan_file) if has_plan else None
    check_unit_names(plan)
    ways = brief["plans"]
    if plan and "goals" in plan:  # these replace the goals read from the mission
        brief["plans"] = ways = plan["goals"]
    else:
        ways = ways + brief.get("newPlans", [])
    if plan and "protect" in plan:
        brief["protect"] = sorted({*brief["protect"], *plan["protect"]})

    settings = {
        "mission": args.mission,
        "brief": brief,
        "limits": read_json(args.limits) if args.limits else {},
        "plan": plan,
        "frameskip": args.frameskip,
        "speed": int(args.speed),
    }
    # The map's numbers of the players, and those to treat as enemies
    settings["slots"], settings["foes"] = missions.players(args.mission, ways)
    if args.branches:
        settings["branches"] = json.loads(args.branches)
    if args.film:
        settings["film"] = True  # the bot's camera keeps its shots for longer (Camera.scala)
    if args.tape:
        settings["tapeUntil"] = int(args.tape[1])
    return settings


def version_parts(args, settings):
    """Everything the game depends on, for telling versions apart (version.py)."""
    repeat = None
    if args.repeat:
        with open(f"{ROOT}/game/tick.c", "rb") as file:
            clock = version.sha(file.read())
        repeat = [int(args.seed), int(args.step), clock, int(args.tick)]
    return version.parts(settings, args.jar, args.limit, args.sync, repeat=repeat)


def prepare_folder(out, args, settings):
    """Make the run folder. The bot sees out/read as its own read folder."""
    os.makedirs(f"{out}/read")
    shutil.copy(args.jar, f"{out}/bot.jar")
    write_json(f"{out}/read/PurpleWave.config.json", version.CONFIG)
    if args.tape:
        shutil.copy(f"{args.tape[0]}/tape.txt", f"{out}/read/tape.txt")
    write_json(f"{out}/read/campaign.json", settings, indent=1)


def git(*command):
    done = subprocess.run(["git", "-C", ROOT, *command], capture_output=True, text=True)
    return done.stdout.strip()


class RunRecord:
    """run.json: what was played and how it went. trials.py reads it, also during the game."""

    def __init__(self, out, args, parts):
        self.path = f"{out}/run.json"
        edits = "+edits" if git("status", "--porcelain", "-uno") else ""
        self.info = {
            "mission": args.mission,
            "seed": int(args.seed),
            "limits": args.limits,
            "by": args.by,
            "key": version.key(parts),
            "family": version.family(parts),
            "parts": parts,
            "jar_commit": args.jar_commit,
            # Of this working copy. The jar may be older; the key tells which code played
            "git_commit": git("rev-parse", "--short", "HEAD") + edits,
            "pid": os.getpid(),
            "started": None,
            "ended": None,
            "result": None,
            "frame": None,
        }
        self.update()

    def update(self, **changes):
        self.info.update(changes)
        # Replaced in one step, so that a reader never sees half a file
        write_json(f"{self.path}.part", self.info, indent=1)
        os.replace(f"{self.path}.part", self.path)


def wait_for_place():
    """Wait until fewer than PLACE_COUNT games run, as too many at once slow each other to a crawl.

    Returns the locked file. The place is free again when the file is closed or this process ends.
    """
    os.makedirs(PLACES, exist_ok=True)
    while True:
        count = os.environ.get("PW_MAX_GAMES") or PLACE_COUNT
        for number in range(int(count)):
            place = open(f"{PLACES}/{number}", "w")
            try:
                fcntl.flock(place, fcntl.LOCK_EX | fcntl.LOCK_NB)
                return place
            except OSError:
                place.close()
        time.sleep(2)


def docker_command(out, name, args):
    java = []
    if args.sync:
        java.append("-Dpurplesync=true")
    if args.repeat:
        java.append(f"-Dpurplerepeat={args.seed} -Dpurplestep={args.step}")

    environment = {
        "MISSION": args.mission,
        "SPEED": args.speed,
        "TICK": args.tick,
        "SEED": args.seed,
        "LIMIT": args.limit,
        "JAVA_ARGS": " ".join(java),
        "OWNER": f"{os.getuid()}:{os.getgid()}",
        "RACE": missions.race(args.mission),
        "MAPEXT": missions.extension(args.mission),
    }
    # run.sh loads /tick.dll into the game. For a film that is film.dll, which then loads the clock
    # of a repeatable game from /count.dll
    clock = "count.dll" if args.film else "tick.dll"
    volumes = [
        f"{os.path.dirname(missions.map_file(args.mission))}:/maps:ro",
        f"{ROOT}/game/run.sh:/opt/run.sh:ro",
        *([f"{ROOT}/game/tick.dll:/{clock}:ro"] if args.repeat else []),
        f"{out}/bot.jar:/bot.jar:ro",
        f"{out}/read:/read:ro",
        f"{out}:/out",
    ]

    start = []
    if args.film:
        environment["SOUND"] = "ON" if args.sound else "OFF"
        volumes += [
            f"{ROOT}/game/film.dll:/tick.dll:ro",
            f"{ROOT}/game/film.sh:/opt/film.sh:ro",
            f"{ROOT}/game/listen.py:/opt/listen.py:ro",
        ]
        start = ["/opt/film.sh"]

    command = ["docker", "run", "--rm", "--name", name, *version.BOX, *version.placement()]
    if args.film:
        command += ["--entrypoint", "bash"]
    for key, value in environment.items():
        command += ["-e", f"{key}={value}"]
    for volume in volumes:
        command += ["-v", volume]
    return [*command, version.IMAGE, *start]


def read_log(out):
    path = f"{out}/bot.log"
    if not os.path.exists(path):
        return ""
    with open(path, errors="replace") as file:
        return file.read()


def warn_of_unreachable_goals(out):
    """Print which goals cannot be reached on foot, as soon as the bot has logged it.

    Returns whether to look again: False once the bot has checked its goals.
    """
    try:
        log = read_log(out)
    except OSError:
        return True
    for line in re.findall(r"CAMPAIGN (NOT REACHED ON FOOT.*)", log):
        print(f"*** {line[:600]} ***", flush=True)
    return "WALKMAP" not in log


def play_once(command, name, out):
    """Run the game to its end. Returns False if it had to be stopped before its first frame.

    That happens now and then: the bot connects and nothing follows.
    """
    game = subprocess.Popen(command)
    begun = stopped = False
    looking = True
    while game.poll() is None:
        time.sleep(1)
        looking = looking and warn_of_unreachable_goals(out)
        if begun or stopped:
            continue
        try:
            log = read_log(out)
            begun = "CAMPAIGN at 0" in log
            hung = (
                not begun
                and "Connection successful" in log
                and time.time() - os.path.getmtime(f"{out}/bot.log") > SILENCE
            )
        except OSError:
            continue  # the log is not there yet
        if hung:
            stopped = True
            subprocess.run(["docker", "stop", "-t", "2", name], capture_output=True)
    return not stopped


def play(command, name, out):
    """Run the game, and start it again if it never shows its first frame."""
    for attempt in range(1, STARTS + 1):
        if play_once(command, name, out):
            return
        print(f"no first frame, started again ({attempt})", flush=True)
        os.replace(f"{out}/bot.log", f"{out}/hung-{attempt}.log")
        time.sleep(2)


def outcome(log):
    """The result fields of run.json, from the bot's log."""
    ended = re.search(r"Game ended in (victory|defeat)", log)
    # Exit code 124 means out of time. Without this line the container was stopped from outside
    exit_line = re.search(r"bot exit (\d+)", log)
    exit_code = int(exit_line[1]) if exit_line else None

    if ended:
        result = ended[1]
    elif exit_code == 124:
        result = "timeout"
    else:
        result = "unfinished"

    frames = re.findall(r"CAMPAIGN (?:at|RESULT \S+ \w+ frame) (\d+)", log)
    return {
        "result": result,
        "exit": exit_code,
        "fps": version.pace(log),
        "frame": max(map(int, frames), default=0),
    }


def film_contents(out):
    """What the film holds. Its pictures are counted, so that missing ones are noticed."""
    try:
        with open(f"{out}/film.txt") as file:
            lines = file.read().splitlines()
    except OSError:
        return {"pictures": 0}
    # The last line may be cut off
    rows = [line.split() for line in lines if not line.startswith("#") and line.count(" ") == 3]
    count = ["ffprobe", "-v", "error", "-select_streams", "v", "-count_packets"]
    count += ["-show_entries", "stream=nb_read_packets", "-of", "csv=p=0", f"{out}/film.mp4"]
    pictures = subprocess.run(count, capture_output=True, text=True).stdout.strip()
    return {
        "pictures": int(pictures or 0),
        "last_frame": int(rows[-1][0]) if rows else None,
        "not_drawn": sum(int(row[1]) for row in rows),
        "notes": [line[2:] for line in lines if line.startswith("#")],
    }


def check_libraries(args):
    """Stop if a library that the game needs is not built.

    Docker would make an empty folder in place of the missing file, and the game would run without
    the library and without a warning.
    """
    if args.repeat and not os.path.isfile(f"{ROOT}/game/tick.dll"):
        sys.exit("--repeat needs game/tick.dll. Build it with game/build_tick.sh")
    if args.film and not os.path.isfile(f"{ROOT}/game/film.dll"):
        sys.exit("--film needs game/film.dll. Build it with game/build_film.sh")


def main():
    args = arguments()
    if not args.key:
        check_libraries(args)
    settings = campaign_settings(args)
    parts = version_parts(args, settings)
    if args.key:
        print(version.family(parts))
        return

    started = time.strftime("%m%d-%H%M%S")
    out = os.path.abspath(args.out or f"{ROOT}/out/{started}-{args.mission}")
    prepare_folder(out, args, settings)
    record = RunRecord(out, args, parts)

    place = wait_for_place()
    record.update(started=time.time(), load=os.getloadavg()[0])
    name = container_name(out)
    play(docker_command(out, name, args), name, out)
    end = outcome(read_log(out))
    record.update(ended=time.time(), **end)
    place.close()
    if args.film:
        record.update(film=film_contents(out))
        print("film:", json.dumps(record.info["film"]))

    # Only a game that ended by itself is won or lost; running out of time is "unfinished" here
    result = end["result"] if end["result"] in ("victory", "defeat") else "unfinished"
    print(json.dumps({"mission": args.mission, "result": result, "out": out}))
    if result != "victory":
        # Only a win keeps its bot, so that it can be played again, and its film
        for file in ("bot.jar", "film.mp4", "sound.flac"):
            if os.path.exists(f"{out}/{file}"):
                os.remove(f"{out}/{file}")


if __name__ == "__main__":
    main()
