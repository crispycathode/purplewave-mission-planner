"""What the map tools share: reading the parts of a mission's own file, scenario.chk.

The file is a row of sections, each a name of four letters, a length and that many bytes. The
numbers of units, players, conditions and actions are the game's own.
"""

import os
import re
import struct
import sys
from collections import namedtuple

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from project import ROOT, read_log

TILE = 32  # pixels
CELLS = 4  # cells of the walk map in a tile, each way

# What controls a player, in the section OWNR
RESCUABLE, COMPUTER, HUMAN = 3, 5, 6

FORCES = range(18, 22)  # the groups of players that stand for the four forces

START_LOCATION = 214
HALLS = (106, 131, 132, 133, 154)  # Command Center, Hatchery, Lair, Hive, Nexus
MINERALS = (176, 177, 178)

UNIT_SIZE = 36
PLACE_SIZE = 20
TRIGGER_SIZE = 2400
CONDITIONS = slice(0, 320)
ACTIONS = slice(320, 2368)
RUNS_FOR = 2372  # from here on, a byte for each group of players the trigger runs for
IGNORED = 2  # the flag of a condition or action that is switched off

# Types of conditions
COMMAND, BRING, SWITCH, ELAPSED, DEATHS, ALWAYS = 2, 3, 11, 12, 15, 22
# How a condition compares; for a switch, SET means that it is on
AT_LEAST, AT_MOST, SET = 0, 1, 2

# Types of actions
VICTORY, DEFEAT, PRESERVE, WAIT, SET_SWITCH, SET_RESOURCES = 1, 2, 3, 4, 13, 26
CREATE = (11, 44)  # the second gives the units properties of their own

Condition = namedtuple("Condition", "place group number unit compare type detail flags")
Action = namedtuple("Action", "place text sound time group target unit type number flags")


def scenario(mission):
    with open(f"{ROOT}/private/chk/{mission}/staredit/scenario.chk", "rb") as file:
        return file.read()


def section_list(chk):
    """(name, contents) of each section, in the order of the file."""
    found = []
    position = 0
    while position + 8 <= len(chk):
        name = chk[position : position + 4].decode("latin1")
        (length,) = struct.unpack_from("<i", chk, position + 4)
        found.append((name, chk[position + 8 : position + 8 + length]))
        position += 8 + length
    return found


def sections(chk):
    return dict(section_list(chk))


def join_sections(found):
    return b"".join(
        name.encode("latin1") + struct.pack("<i", len(contents)) + contents
        for name, contents in found
    )


def split(contents, size):
    """The rows of a section whose rows all have this size."""
    return [contents[start : start + size] for start in range(0, len(contents) - size + 1, size)]


def string(chk_sections, number):
    """A text of the map by its number. 0 stands for no text."""
    if not number:
        return ""
    strings = chk_sections["STR "]
    (start,) = struct.unpack_from("<H", strings, 2 * number)
    return strings[start : strings.index(b"\0", start)].decode("latin1")


def places(chk_sections):
    """(number, number of its name, box in tiles) of each place that triggers can refer to."""
    contents = chk_sections["MRGN"]
    for index in range(len(contents) // PLACE_SIZE):
        left, top, right, bottom, name, _ = struct.unpack_from(
            "<4I2H", contents, index * PLACE_SIZE
        )
        if right or bottom:
            box = [min(left, right), min(top, bottom), max(left, right), max(top, bottom)]
            yield index + 1, name, [edge // TILE for edge in box]


def conditions(trigger):
    found = map(Condition._make, struct.iter_unpack("<3IH4B2x", trigger[CONDITIONS]))
    return [each for each in found if each.type and not each.flags & IGNORED]


def actions(trigger):
    found = map(Action._make, struct.iter_unpack("<6IH3B3x", trigger[ACTIONS]))
    return [each for each in found if each.type and not each.flags & IGNORED]


def is_building(kind):
    return 106 <= kind <= 175


def walk_map(run):
    """Where one can walk, as the bot logged it in this run: rows of cells of 8 pixels.

    None if the log does not hold it.
    """
    found = re.search(r"WALKMAP (.*)", read_log(f"{run}/bot.log"))
    if not found:
        return None
    rows = found[1].split()
    return [[bit == "1" for digit in row for bit in f"{int(digit, 16):04b}"] for row in rows]


def nearest(places_to_try, middle):
    """The place closest to `middle`."""
    return min(
        places_to_try,
        key=lambda place: (place[0] - middle[0]) ** 2 + (place[1] - middle[1]) ** 2,
    )
