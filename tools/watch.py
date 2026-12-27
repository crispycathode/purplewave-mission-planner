#!/usr/bin/env python3
"""Print each new warning from the games being played now, one line each, until none is running.

It only reads logs and asks Docker which games run; it never touches a game. The warnings are those
of diagnose.py.
"""

import argparse
import sys
import time

from diagnose import Run, games, likely, warnings
from project import ROOT

PATIENCE = 30  # seconds without any game before it stops: a queue leaves short gaps between games


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument(
        "seconds", type=float, nargs="?", default=10.0, help="between looks (default 10, least 1)"
    )
    return parser.parse_args()


def news(run, told):
    """Lines for the warnings that were not told yet. They are added to `told`."""
    new = [warning for warning, _ in warnings(run) if (run.name, warning.kind) not in told]
    told |= {(run.name, warning.kind) for warning in new}
    return [
        f"[{run.name} {run.mission}] frame {warning.frame} {warning.kind.upper()}: {warning.text}"
        for warning in new
    ]


def farewell(run):
    result = run.result or "unfinished"
    problem = likely(run, warnings(run))
    return f"[{run.name} {run.mission}] END {result} frame {run.frame}, {problem}"


def watch(pause):
    """Look at all games every `pause` seconds. Returns the exit code."""
    told = set()
    playing = set()
    idle_looks = 0
    while idle_looks * pause < PATIENCE:
        now = games()
        if now is None:
            print("docker does not answer", flush=True)
            return 1

        for name in sorted(now | playing):  # those that just ended get a last look
            run = Run(f"{ROOT}/out/{name}")
            for line in news(run, told):
                print(line, flush=True)
            if name not in now:
                print(farewell(run), flush=True)

        playing = now
        idle_looks = 0 if now else idle_looks + 1
        time.sleep(pause)
    print("no game is running", flush=True)
    return 0


def main():
    args = arguments()
    try:
        sys.exit(watch(max(1.0, args.seconds)))
    except KeyboardInterrupt:
        pass


if __name__ == "__main__":
    main()
