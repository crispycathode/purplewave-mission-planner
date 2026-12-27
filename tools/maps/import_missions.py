#!/usr/bin/env python3
"""Copy the campaign's mission files from your own copy of StarCraft into private/chk.

Give the folder that holds the missions as they lie in the game's files, each in a folder of its
own with the mission's file at staredit/scenario.chk, for example

    SOURCE/campaign/protoss/protoss01/staredit/scenario.chk

The folder is searched to any depth, so SOURCE may be the top of the extracted game files or the
folder of one campaign. Each mission found is copied to private/chk/MISSION/staredit/scenario.chk,
where MISSION is the name of its folder with a capital first letter (Protoss01). After this,
make_maps.py wraps them as maps that the game can open.
"""

import argparse
import os
import shutil
import sys

from mapdata import ROOT

MISSION_FILE = ("staredit", "scenario.chk")


def missions(source):
    """Each mission under the folder: its name and the path of its scenario.chk."""
    found = {}
    for folder, _, files in os.walk(source):
        parts = folder.split(os.sep)
        names = [name for name in files if name.lower() == MISSION_FILE[1]]
        if not names or len(parts) < 2 or parts[-1].lower() != MISSION_FILE[0]:
            continue
        mission = parts[-2][:1].upper() + parts[-2][1:].lower()
        path = os.path.join(folder, names[0])
        if mission in found:
            sys.exit(f"two missions are named {mission}: {found[mission]} and {path}")
        found[mission] = path
    return found


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument(
        "source", help="a folder of your own StarCraft files that holds the missions"
    )
    parser.add_argument(
        "chk_dir",
        nargs="?",
        default=f"{ROOT}/private/chk",
        help="where the mission files go (private/chk)",
    )
    return parser.parse_args()


def main():
    args = arguments()
    found = missions(args.source)
    if not found:
        sys.exit(f"no MISSION/staredit/scenario.chk under {args.source}")
    for mission, path in sorted(found.items()):
        target = f"{args.chk_dir}/{mission}/staredit/scenario.chk"
        os.makedirs(os.path.dirname(target), exist_ok=True)
        shutil.copyfile(path, target)
        print(target)


if __name__ == "__main__":
    main()
