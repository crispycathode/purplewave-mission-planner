#!/usr/bin/env python3
"""Run this project's own tests. No game is played.

There are two kinds: tests/test_*.py for the tools, and the bot's test programs in bot/tests, which
are compiled against the built jar in Docker. Tests whose inputs have not changed since they passed
are left out.
"""

import argparse
import glob
import os
import re
import subprocess
import sys
import time
from collections import namedtuple

import version
from project import PRIVATE, ROOT, read_json, write_json

RESULTS = f"{ROOT}/build/tests.json"
COMPILED = f"{ROOT}/build/tests"
JAR = f"{ROOT}/bot/target/PurpleWave-1.0.jar"

IMAGE = "maven:3.9-eclipse-temurin-8"

# As the container sees them
JAR_INSIDE = "/src/target/PurpleWave-1.0.jar"
SCALA_INSIDE = ":".join(
    f"/m2/org/scala-lang/scala-{part}/2.12.18/scala-{part}-2.12.18.jar"
    for part in ("compiler", "library", "reflect")
)

# `key` stands for all inputs of a test, and `run` runs it
Test = namedtuple("Test", "name key run")


def content(files):
    """A hash of these files, with their names."""
    hashes = []
    for path in sorted(files):
        with open(path, "rb") as file:
            hashes.append([os.path.relpath(path, ROOT), version.sha(file.read())])
    return version.sha(hashes)


# ---- the tests of the tools ----


def tool_tests():
    """Any tool may use another, so all of them are inputs.

    The test of briefs also reads the maps, and that of fixtures the maps and the logs of all games
    played.
    """
    code = content(
        path
        for folder in ("tools", "tests")
        for kind in ("py", "json")
        for path in glob.glob(f"{ROOT}/{folder}/**/*.{kind}", recursive=True)
    )
    maps = content(glob.glob(f"{PRIVATE}/chk*/*/staredit/scenario.chk"))
    logs = glob.glob(f"{ROOT}/out/*/bot.log")
    games = version.sha(sorted((log, os.path.getsize(log)) for log in logs))

    for path in sorted(glob.glob(f"{ROOT}/tests/test_*.py")):
        name = os.path.basename(path)[: -len(".py")]
        inputs = [code]
        if "brief" in name:
            inputs += [maps]
        if "fixture" in name:
            inputs += [maps, games]
        yield Test(name, version.sha(inputs), lambda path=path: run_tool_test(path))


def run_tool_test(path):
    return subprocess.run([sys.executable, path], cwd=ROOT, capture_output=True, text=True)


# ---- the tests of the bot ----


def bot_tests():
    """All bot code is an input to each: a test cannot tell which of it matters."""
    if not os.path.exists(JAR):
        print("no jar: the bot's tests are left out, build it first")
        return
    macros = glob.glob(f"{ROOT}/bot/src-macros/**/*.scala", recursive=True)
    shared = [version.code(JAR), content(macros)]
    for path in sorted(glob.glob(f"{ROOT}/bot/tests/**/*.scala", recursive=True)):
        with open(path) as file:
            program = main_object(file.read())
        if not program:
            continue  # a helper, not a test
        name = program.split(".")[-1]
        key = version.sha([*shared, content([path])])
        yield Test(name, key, lambda path=path, program=program: run_bot_test(path, program))


def main_object(source):
    """The full name of the program in a Scala file, or None if there is none."""
    main = re.search(r"^\s*object (\w+) extends App", source, re.M)
    if not main:
        return None
    before = source[: main.start()]
    # The package clause for the whole file, and the braces that are still open around the program
    packages = re.findall(r"^\s*package ([\w.]+)\s*$", before, re.M)
    since_last_brace = re.split(r"^\}", before, flags=re.M)[-1]
    packages += re.findall(r"^\s*package ([\w.]+)\s*\{", since_last_brace, re.M)
    return ".".join([*packages, main[1]])


def run_bot_test(path, program):
    name = program.split(".")[-1]
    source = "/src/" + os.path.relpath(path, f"{ROOT}/bot")
    macros = "src-macros/Utilities/TernaryMacros.scala"
    macros += " src-macros/Mathematics/Functions/ReduceMacros.scala"
    game_builder = "3rdparty/jbwapi/src/test/java/bwapi/GameBuilder.java"
    compiler = "scala.tools.nsc.Main -usejavacp"
    return run_in_docker(
        f"""set -e
        mkdir -p /t/macros /t/{name}
        [ -e /t/macros/Utilities ] ||
            java -cp {SCALA_INSIDE}:{JAR_INSIDE} {compiler} -d /t/macros {macros}
        [ -e /t/macros/bwapi ] ||
            javac -nowarn -cp {JAR_INSIDE} -d /t/macros {game_builder}
        java -cp {SCALA_INSIDE}:{JAR_INSIDE}:/t/macros {compiler} -nowarn \
            -Ymacro-classpath /t/macros:{JAR_INSIDE} -d /t/{name} {source}
        # Some tests read maps from jbwapi's own folder, so they run there
        cd 3rdparty/jbwapi
        java -cp /t/{name}:/t/macros:{JAR_INSIDE} {program}
        """
    )


def run_in_docker(script):
    command = ["docker", "run", "--rm", "--cpus", "4"]
    command += ["--cpu-shares", os.environ.get("PW_CPU_SHARES", "256")]
    if os.environ.get("PW_CPUSET"):
        command += ["--cpuset-cpus", os.environ["PW_CPUSET"]]
    command += ["--network", "none", "--user", f"{os.getuid()}:{os.getgid()}"]
    command += ["-v", f"{ROOT}/build/m2:/m2:ro", "-v", f"{ROOT}/bot:/src:ro"]
    command += ["-v", f"{COMPILED}:/t", "-w", "/src", IMAGE, "sh", "-c", script]
    return subprocess.run(command, capture_output=True, text=True)


# ---- running them ----


def passed_before(record, test, times):
    runs = record.get("runs", [])
    return record.get("key") == test.key and all(runs) and len(runs) >= times


def run_test(test, times):
    """Run a test so many times and print how it went. Returns whether it passed each time."""
    begin = time.time()
    done = [test.run() for _ in range(times)]
    passed = [each.returncode == 0 for each in done]
    if all(passed):
        verdict = "passed"
    elif any(passed):
        verdict = f"FLAKY, passed {sum(passed)} of {times}"
    else:
        verdict = "FAILED"
    print(f"{test.name}: {verdict} ({time.time() - begin:.0f} s)", flush=True)

    output = (done[-1].stdout + done[-1].stderr).strip().split("\n")
    if all(passed):
        output = [line for line in output if "SKIPPED" in line]  # part of its checks
    else:
        output = output[-6:]
    for line in output:
        print(f"    {line}")
    return passed


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("names", metavar="NAME", nargs="*", help="only these tests")
    parser.add_argument("--force", action="store_true", help="run the unchanged ones too")
    parser.add_argument(
        "--repeat",
        metavar="N",
        type=int,
        default=1,
        help="run each N times, and name those that do not agree with themselves",
    )
    return parser.parse_args()


def main():
    args = arguments()
    os.makedirs(COMPILED, exist_ok=True)
    known = read_json(RESULTS) if os.path.exists(RESULTS) else {}
    failed = False
    for test in [*tool_tests(), *bot_tests()]:
        if args.names and test.name not in args.names:
            continue
        if not args.force and passed_before(known.get(test.name, {}), test, args.repeat):
            print(f"{test.name}: unchanged, passed before")
            continue
        passed = run_test(test, args.repeat)
        failed = failed or not all(passed)
        known[test.name] = {"key": test.key, "runs": passed}
        write_json(RESULTS, known, indent=1)
    sys.exit(failed)


if __name__ == "__main__":
    main()
