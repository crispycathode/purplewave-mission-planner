"""The names of the missions, and what follows from a name.

A name says where the mission's map is and which race the bot plays. A name with "-something" after
it is a fixture of that mission. The Brood War campaigns have an "X" in front.
"""

import os
import re
import struct

import project


def numbered(prefix, first, last):
    return [f"{prefix}{number:02d}" for number in range(first, last + 1)]


CAMPAIGNS = {
    "Protoss": numbered("Protoss", 1, 10),
    # Numbered as the campaign numbers them. The game's own files count two unused maps as well;
    # import_missions.py gives each file its mission's name
    "Terran": numbered("Terran", 1, 10),
    "TerranTutorial": ["TerranTutorial"],
    "Zerg": numbered("Zerg", 1, 10),
    "XProtoss": numbered("XProtoss", 1, 8),
    "XTerran": [
        *numbered("XTerran", 1, 4),
        "XTerran05a",
        "XTerran05b",
        *numbered("XTerran", 6, 8),
    ],
    "XZerg": [
        *numbered("XZerg", 1, 3),
        *(f"XZerg04{part}" for part in "abcdef"),
        *numbered("XZerg", 5, 10),
    ],
    "XBonus": ["XBonus"],
}
NAMES = [name for campaign in CAMPAIGNS.values() for name in campaign]


def base(name):
    """The mission that a fixture is made of."""
    return name.split("-")[0]


def full(word):
    """A mission as a list of games may write it: a name, or a number for a Protoss mission."""
    return f"Protoss{word.zfill(2)}" if word.isdigit() else word


def tag(name):
    """The mission as it appears in the names of runs: p05 for Protoss05, else the name."""
    return f"p{name[len('Protoss') :]}" if re.fullmatch(r"Protoss\d\d", name) else name


def race(name):
    """What the bot plays. Other maps, such as the tutorials and the bonus mission, are Protoss."""
    found = re.match(r"X?(Protoss|Terran|Zerg)", base(name))
    return found[1] if found else "Protoss"


def extension(name):
    """Brood War maps are .scx files."""
    return "scx" if base(name).startswith("X") else "scm"


def first_of(paths):
    """The first of these files that exists, or else the first."""
    return next((path for path in paths if os.path.exists(path)), paths[0])


def scenario_file(name):
    """The mission's scenario.chk. A second pair of folders, chk2 and maps2, is looked in too."""
    return first_of(
        [f"{project.PRIVATE}/{folder}/{name}/staredit/scenario.chk" for folder in ("chk", "chk2")]
    )


def map_file(name):
    """The map that the game opens."""
    return first_of(
        [f"{project.PRIVATE}/{folder}/{name}.{extension(name)}" for folder in ("maps", "maps2")]
    )


def controllers(name):
    """What controls each of the eight players, from the section OWNR; 0 for nobody."""
    with open(scenario_file(name), "rb") as file:
        chk = file.read()
    position = 0
    while position + 8 <= len(chk):
        (length,) = struct.unpack_from("<i", chk, position + 4)
        if chk[position : position + 4] == b"OWNR":
            return chk[position + 8 : position + 16]
        position += 8 + length
    return b""


def players(name, ways):
    """What the bot needs to know about the players, for these ways to win.

    Returns the map's numbers of those that take part, in order, as the game numbers only those;
    and those that a way wants destroyed.
    """
    owner = controllers(name)
    wanted = {
        player
        for way in ways
        for goal in way
        if goal["type"] in ("destroy", "kill")
        for player in goal.get("players", [])
    }
    return [number for number, who in enumerate(owner) if who], sorted(wanted)
