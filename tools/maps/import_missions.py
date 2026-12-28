#!/usr/bin/env python3
"""Copy the campaign's mission files from your own copy of StarCraft into private/chk.

Give the folder that holds the missions as they lie in the game's files, each in a folder of its
own with the mission's file at staredit/scenario.chk, for example

    SOURCE/campaign/protoss/protoss01/staredit/scenario.chk

The folder is searched to any depth, so SOURCE may be the top of the extracted game files or the
folder of one campaign. Each mission found is copied to private/chk/MISSION/staredit/scenario.chk,
where MISSION is the name of its folder with a capital first letter (Protoss01). Brood War's
folders (EXPProtoss, EXPTerran, EXPZerg) give the names an "X" in front (XProtoss01, XBonus), and
the Zerg and Terran tutorials are named ZergTutorial and TerranTutorial. After this, make_maps.py
wraps them as maps that the game can open.

The original Terran campaign plays only ten of its twelve files. The files terran07 and terran10 are
left out, and terran08, 09, 11 and 12 become the missions Terran07 to Terran10.
"""

import argparse
import os
import shutil
import sys

import mapdata  # noqa: F401  (finds project.py)
from project import PRIVATE

MISSION_FILE = ("staredit", "scenario.chk")

# The files of the original Terran campaign whose numbers are not their mission's. None: not played
TERRAN_FILES = {
    "Terran07": None,
    "Terran08": "Terran07",
    "Terran09": "Terran08",
    "Terran10": None,
    "Terran11": "Terran09",
    "Terran12": "Terran10",
}


def mission_name(campaign, folder):
    """The mission's name, from the folder of its campaign and its own.

    None if the campaign does not play that file.
    """
    mission = folder[:1].upper() + folder[1:].lower()
    campaign = campaign.lower()
    if campaign.startswith("exp"):
        return f"X{mission}"
    if mission == "Tutorial" and campaign in ("terran", "zerg"):
        return f"{campaign.capitalize()}Tutorial"
    return TERRAN_FILES.get(mission, mission)


def missions(source):
    """Each mission under the folder: its name and the path of its scenario.chk."""
    found = {}
    for folder, _, files in os.walk(source):
        parts = folder.split(os.sep)
        names = [name for name in files if name.lower() == MISSION_FILE[1]]
        if not names or len(parts) < 2 or parts[-1].lower() != MISSION_FILE[0]:
            continue
        mission = mission_name(parts[-3] if len(parts) > 2 else "", parts[-2])
        if mission is None:
            continue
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
        default=f"{PRIVATE}/chk",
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
