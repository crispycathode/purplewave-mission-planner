#!/usr/bin/env python3
"""Checks tools/maps/brief.py and goals.py. No game or Docker is needed.

The rules are checked on small maps made here. The ten Protoss missions, if their maps are at hand,
must keep giving the same briefs: tests/brief_protoss.json holds a hash of every entry, and no map
data. With --write it records the present briefs as the ones to keep.
"""

import hashlib
import json
import os
import struct
import sys
import tempfile
import unittest
from unittest import mock

import support

# isort: split
import missions
import project
from brief import brief

KEPT = f"{support.ROOT}/tests/brief_protoss.json"
TEN = missions.CAMPAIGNS["Protoss"]

# The players of the small maps: us (0), the computer (1), a friend to rescue (2), a second
# computer (3). Every map has two places
US, FOE, EVERY_FOE, ALWAYS = 0, 1, 26, 22
AT_LEAST, AT_MOST, EXACTLY, SET = 0, 1, 10, 2
HERO, COMMAND_CENTER, LAB = 99, 106, 118
BOX1, BOX2 = [10, 10, 12, 12], [20, 20, 22, 22]


def hashes(name):
    return {
        key: hashlib.sha256(json.dumps(value, sort_keys=True).encode()).hexdigest()[:12]
        for key, value in brief(name).items()
    }


def condition(kind, player=US, n=0, unit=0, how=AT_LEAST, place=0, detail=0):
    return struct.pack("<3IH4B2x", place, player, n, unit, how, kind, detail, 0)


def action(kind, place=0, time=0, player=0, target=0, unit=0, n=0):
    return struct.pack("<6IH3B", place, 0, 0, time, player, target, unit, kind, n, 0) + bytes(3)


def trigger(conditions, actions, player=US):
    runs_for = bytearray(28)
    runs_for[player] = 1
    return (
        b"".join(conditions).ljust(320, b"\0")
        + b"".join(actions).ljust(2048, b"\0")
        + bytes(4)
        + bytes(runs_for)
    )


VICTORY, DEFEAT = action(1), action(2)


def scenario(triggers, units):
    def section(name, contents):
        return name.encode() + struct.pack("<i", len(contents)) + contents

    places = b"".join(
        struct.pack("<4I2H", *(edge * 32 for edge in box), 0, 0) for box in (BOX1, BOX2)
    )
    placed = b"".join(
        struct.pack("<I3H6xB", 0, x * 32, y * 32, unit, player).ljust(36, b"\0")
        for player, unit, x, y in units
    )
    return b"".join(
        section(name, contents)
        for name, contents in (
            ("OWNR", bytes([6, 5, 3, 5, 0, 0, 0, 0])),
            ("FORC", bytes([0, 1, 0, 1, 0, 0, 0, 0])),
            ("STR ", struct.pack("<2H", 1, 4) + b"\0"),
            ("MRGN", places),
            ("UNIT", placed),
            ("TRIG", b"".join(triggers)),
        )
    )


def read(triggers, units=((US, HERO, 2, 2), (FOE, COMMAND_CENTER, 40, 40))):
    """The brief of a small map, under the name of a Zerg mission."""
    with tempfile.TemporaryDirectory() as folder:
        os.makedirs(f"{folder}/chk/Zerg01/staredit")
        with open(f"{folder}/chk/Zerg01/staredit/scenario.chk", "wb") as file:
            file.write(scenario(triggers, units))
        with mock.patch.object(project, "PRIVATE", folder):
            return brief("Zerg01")


def kinds(ways):
    return [[goal["type"] for goal in way] for way in ways]


class Rules(unittest.TestCase):
    def test_a_chain_of_switches(self):
        found = read(
            [
                trigger([condition(3, n=1, unit=HERO, place=1)], [action(13, target=5, n=4)]),
                # Another player's trigger counts
                trigger(
                    [condition(11, how=SET, detail=5)], [action(13, target=6, n=4)], player=FOE
                ),
                trigger([condition(11, how=SET, detail=6)], [VICTORY]),
            ]
        )
        self.assertEqual(found["plans"], [[{"type": "bring", "unit": HERO, "n": 1, "box": BOX1}]])
        self.assertNotIn("newPlans", found)

    def test_a_loop_of_switches(self):
        found = read(
            [
                trigger([condition(11, how=SET, detail=1)], [action(13, target=2, n=4)]),
                trigger([condition(11, how=SET, detail=2)], [action(13, target=1, n=4)]),
                trigger([condition(11, how=SET, detail=1)], [VICTORY]),
            ]
        )
        self.assertEqual((found["win"] != [], found["plans"]), (True, [[]]))

    def test_a_unit_the_script_hands_over_is_no_goal_for_the_bot(self):
        found = read(
            [
                trigger([condition(3, n=1, unit=HERO, place=1)], [action(13, target=5, n=4)]),
                trigger(
                    [condition(11, how=SET, detail=5)],
                    [action(44, place=2, player=US, unit=3, n=1), action(13, target=6, n=4)],
                ),
                trigger(
                    [condition(11, how=SET, detail=6), condition(3, n=1, unit=3, place=2)],
                    [VICTORY],
                ),
            ]
        )
        self.assertEqual(found["plans"], [[{"type": "bring", "unit": HERO, "n": 1, "box": BOX1}]])
        staged = [
            (goal["unit"], goal["stage"], goal.get("scripted")) for goal in found["newPlans"][0]
        ]
        self.assertEqual(staged, [(HERO, 1, None), (3, 2, True)])

    def test_exactly_none(self):
        found = read(
            [
                trigger(
                    [condition(2, player=EVERY_FOE, unit=COMMAND_CENTER, how=EXACTLY)], [VICTORY]
                ),
                trigger([condition(2, unit=HERO, how=EXACTLY)], [DEFEAT]),
            ]
        )
        destroy = {"type": "destroy", "unit": COMMAND_CENTER, "players": [FOE, 3]}
        self.assertEqual(found["plans"], [[{**destroy, "tiles": [[40, 40]]}]])
        self.assertEqual(found["protect"], [HERO])

    def test_countdown_and_deadline(self):
        found = read(
            [
                trigger([condition(3, n=1, unit=HERO, place=1)], [action(14, time=900)]),
                trigger([condition(1, how=AT_MOST)], [VICTORY]),
                trigger([condition(1, how=AT_MOST)], [DEFEAT]),
            ]
        )
        self.assertEqual(kinds(found["plans"]), [["bring"]])
        self.assertEqual(kinds(found["newPlans"]), [["bring", "wait"]])
        self.assertEqual([goal["stage"] for goal in found["newPlans"][0]], [1, 2])
        self.assertEqual(found["deadline"], 900)

    def test_resources_or_what_gives_them(self):
        found = read(
            [
                trigger(
                    [condition(2, player=FOE, unit=COMMAND_CENTER, how=AT_MOST)],
                    [action(26, player=US, target=10500, n=7)],
                ),
                trigger([condition(4, n=10000)], [VICTORY]),
            ]
        )
        self.assertEqual(kinds(found["newPlans"]), [["hoard"], ["destroy"]])
        self.assertEqual(kinds(found["plans"]), [["destroy"]])

    def test_a_building_cannot_be_brought(self):
        found = read([trigger([condition(3, n=1, unit=LAB, place=2)], [VICTORY])])
        self.assertEqual((found["plans"], kinds(found["newPlans"])), ([[]], [["own"]]))


class Protoss(unittest.TestCase):
    def test_the_briefs_are_as_they_were(self):
        here = [name for name in TEN if os.path.exists(missions.scenario_file(name))]
        if not here:
            self.skipTest("no maps")
        with open(KEPT) as file:
            kept = json.load(file)
        for name in here:
            self.assertEqual(hashes(name), kept[name], name)


if __name__ == "__main__":
    if "--write" in sys.argv:
        with open(KEPT, "w") as file:
            json.dump({name: hashes(name) for name in TEN}, file, indent=1)
        sys.exit()
    unittest.main()
