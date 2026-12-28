#!/usr/bin/env python3
"""Checks tools/maps/fixture.py without a game. It needs the mission maps in private/chk.

The snapshots of each played run, and some made up here, are turned into maps. The units on the
map, and those its opening triggers will add, must match the snapshot. Maps are made under names
starting with "zz-test-" and removed afterwards.
"""

import glob
import hashlib
import json
import os
import shutil
import tempfile
import unittest
from collections import Counter, namedtuple

import support

# isort: split
import missions
from fixture import (
    HEROES,
    TALK,
    Map,
    fired,
    kind_of,
    make,
    owner_of,
    place_of,
    read_snapshots,
    unstick,
)
from mapdata import CREATE, RESCUABLE, SET_RESOURCES, START_LOCATION, actions, is_building
from project import PRIVATE

CHK = f"{PRIVATE}/chk"

ZEALOT, NEXUS, SUNKEN_COLONY = 65, 154, 146
TASSADAR, RAYNOR, GANTRITHOR = 79, 19, 82
MARINE, SCV, COMMAND_CENTER, BUNKER = 0, 7, 106, 125
GENERATOR = 200

# Raynor after the rescue in mission 4: kind, x, y, health, shield, energy
RAYNOR_WITH_US = [RAYNOR, 750, 700, 90, 0, 0]

# What the made-up snapshots say we have
MONEY = {"minerals": 111, "gas": 22}
OUR_PAY = [(0, 111), (1, 22)]

# A new map as the game will have it once its opening triggers have run: how many of each kind of
# unit are ours, rescuable and on the map at all, and what the triggers pay us
Outcome = namedtuple("Outcome", "ours friends everybody pay map")


def save_scenario(name, chk):
    os.makedirs(f"{CHK}/{name}/staredit")
    with open(f"{CHK}/{name}/staredit/scenario.chk", "wb") as file:
        file.write(chk)


def outcome(chk):
    name = f"zz-test-{os.getpid()}"
    try:
        save_scenario(name, chk)
        new = Map(name)
    finally:
        shutil.rmtree(f"{CHK}/{name}")

    units = [unit for unit in new.units if kind_of(unit) != START_LOCATION]
    ours = [[kind_of(unit), *place_of(unit)] for unit in units if owner_of(unit) == new.me]
    pay = []
    for number in fired(new, [{"frame": 0, "ours": ours}], lambda kind: 0):
        trigger = new.triggers[number]
        for action in actions(trigger):
            if action.type in CREATE:
                units.append(new.created(trigger, action))
            pays_us = new.runs_for(trigger) == new.me and new.concerns_us(trigger, action)
            if action.type == SET_RESOURCES and pays_us:
                pay.append((action.unit, action.target))
    return Outcome(
        Counter(kind_of(unit) for unit in units if owner_of(unit) == new.me),
        Counter(kind_of(unit) for unit in units if new.controls(owner_of(unit), RESCUABLE)),
        Counter(kind_of(unit) for unit in units if owner_of(unit) < 8),
        pay,
        new,
    )


def units_at_start(mission, joined=lambda unit: False):
    """Our units as a snapshot lists them, with the rescuable ones for whom `joined` is true."""
    played = Map(mission)
    return [
        [kind_of(unit), *place_of(unit), 100, 100, 50]
        for unit in played.units
        if kind_of(unit) != START_LOCATION
        and (
            owner_of(unit) == played.me
            or (played.controls(owner_of(unit), RESCUABLE) and joined(unit))
        )
    ]


def is_tassadar(unit):
    return kind_of(unit) == TASSADAR


def everybody(unit):
    return True


def heroes_of(mission):
    """How many of each kind of unit the mission has, placed or created."""
    first = Map(mission)
    kinds = [kind_of(unit) for unit in first.units]
    for trigger in first.triggers:
        kinds += [action.unit for action in actions(trigger) if action.type in CREATE]
    return Counter(kinds)


class PlayedRuns(unittest.TestCase):
    def test_every_snapshot(self):
        seen = 0
        for run in sorted(glob.glob(f"{support.ROOT}/out/*/")):
            try:
                with open(f"{run}read/campaign.json") as file:
                    mission = json.load(file)["mission"]
                snapshots = read_snapshots(run)
            except (OSError, ValueError, KeyError):
                continue
            if not os.path.exists(missions.scenario_file(mission)):
                continue
            for snapshot in snapshots[1:]:
                with self.subTest(run=run, frame=snapshot["frame"]):
                    self.check(run, mission, snapshot)
                    seen += 1
        print(f"{seen} snapshots of played games checked")

    def check(self, run, mission, snapshot):
        chk, _ = make(run, snapshot["frame"])
        got = outcome(chk)
        wanted = Counter(unit[0] for unit in snapshot["ours"])
        for kind in (set(wanted) | set(got.ours)) - HEROES:
            self.assertEqual(got.ours[kind], wanted[kind], f"unit {kind}")

        if mission.startswith("Protoss05"):
            self.assertEqual((got.everybody[TASSADAR], got.ours[TASSADAR]), (1, 1))
        had = heroes_of(mission.split("-")[0])
        for hero in HEROES:
            self.assertLessEqual(got.everybody[hero], had[hero], f"hero {hero}")

        # A mission without money, such as the tutorial, has nothing to pay
        minerals, gas = snapshot["minerals"], snapshot["gas"]
        if got.pay or minerals + gas:
            self.assertEqual(got.pay[:2], [(0, minerals), (1, gas)])


class MadeUpRuns(unittest.TestCase):
    def run_of(self, mission, *snapshots):
        """The folder of a made-up run. Each snapshot is (frame, ours, gone)."""
        folder = tempfile.mkdtemp(prefix="zz-test-")
        self.addCleanup(shutil.rmtree, folder)
        os.mkdir(f"{folder}/read")
        with open(f"{folder}/read/campaign.json", "w") as file:
            json.dump({"mission": mission}, file)
        with open(f"{folder}/bot.log", "w") as file:
            for frame, ours, gone in snapshots:
                snapshot = {"frame": frame, **MONEY, "ours": ours, "gone": gone}
                file.write(f"0 | SNAPSHOT {json.dumps(snapshot)}\n")
        return folder

    def test_fixture_of_a_fixture(self):
        """Mission 5: the second fixture is made from the map of the first."""
        ours = units_at_start("Protoss05", is_tassadar)
        chk, _ = make(self.run_of("Protoss05", (0, ours, []), (2400, ours, [])), 2400)
        name = f"Protoss05-zz-test-{os.getpid()}"
        self.addCleanup(shutil.rmtree, f"{CHK}/{name}")
        save_scenario(name, chk)

        again, _ = make(self.run_of(name, (0, ours, []), (2400, ours, [])), 2400)
        first, second = outcome(chk), outcome(again)
        self.assertEqual(second.everybody, first.everybody)
        self.assertEqual(second.everybody[TASSADAR], 1)
        self.assertEqual(second.pay, OUR_PAY)

    def test_passenger(self):
        """Tassadar in a Shuttle is in no snapshot, but the mission would be lost without him."""
        ours = units_at_start("Protoss05", is_tassadar)
        others = [unit for unit in ours if unit[0] != TASSADAR]
        chk, info = make(self.run_of("Protoss05", (0, ours, []), (2400, others, [])), 2400)
        got = outcome(chk)
        self.assertEqual((got.ours[TASSADAR], got.everybody[TASSADAR]), (1, 1))
        self.assertTrue(info["notes"])

    def test_not_yet_rescued(self):
        """Mission 4 before we reach Tassadar: he, Raynor and their base stay where they are."""
        ours = units_at_start("Protoss04")
        chk, info = make(self.run_of("Protoss04", (0, ours, []), (2400, ours, [])), 2400)
        got = outcome(chk)
        self.assertEqual(info["rescued"], 0)
        for kind in (TASSADAR, RAYNOR, NEXUS):
            self.assertEqual(got.friends[kind], 1)
        self.assertFalse(got.ours[TASSADAR] or got.ours[RAYNOR])

    def test_created_then_rescued(self):
        """Mission 4 after the rescue: an opening trigger made Raynor, and must not do so again."""
        ours = units_at_start("Protoss04")
        base = [*units_at_start("Protoss04", everybody), RAYNOR_WITH_US]
        run = self.run_of("Protoss04", (0, ours, []), (2400, ours, []), (4800, base, []))
        got = outcome(make(run, 4800)[0])
        for kind in (RAYNOR, NEXUS):
            self.assertEqual((got.ours[kind], got.everybody[kind]), (1, 1))
        self.assertEqual(got.everybody[TASSADAR], 1)
        self.assertEqual(sum(got.friends.values()), 0)
        self.assertEqual(got.pay, OUR_PAY)

    def test_created_for_us(self):
        """Mission 10's Terran base is created for us at the start. Once lost, it stays lost."""
        ours = units_at_start("Protoss10", everybody)
        chk, _ = make(self.run_of("Protoss10", (0, ours, []), (2400, ours, [])), 2400)
        got = outcome(chk)
        for kind in (MARINE, SCV, COMMAND_CENTER, BUNKER):
            self.assertEqual(got.ours[kind], 0)
        self.assertEqual(got.ours[GANTRITHOR], 1)

    def test_gone_building_must_be_that_building(self):
        """A dead Sunken Colony that the enemy built later removes none that the map placed."""
        placed = [unit for unit in Map("Protoss10").units if kind_of(unit) == SUNKEN_COLONY]
        elsewhere = [SUNKEN_COLONY, 5000, 5000]
        first_of_them = [SUNKEN_COLONY, *place_of(placed[0])]
        ours = units_at_start("Protoss10")
        for gone, left in ((elsewhere, len(placed)), (first_of_them, len(placed) - 1)):
            run = self.run_of("Protoss10", (0, ours, []), (2400, ours, [gone]))
            self.assertEqual(outcome(make(run, 2400)[0]).everybody[SUNKEN_COLONY], left)

    def test_no_talk(self):
        """Mission 4's meeting pauses the game for 92 seconds.

        A fixture made after it must not play that again, but keeps the ambush.
        """
        ours = units_at_start("Protoss04")
        base = [*units_at_start("Protoss04", everybody), RAYNOR_WITH_US]
        chk, _ = make(self.run_of("Protoss04", (0, ours, []), (4800, base, [])), 4800)
        new = outcome(chk).map
        types = [
            action.type
            for number in fired(new, [{"frame": 0, "ours": base}], lambda kind: 0)
            for action in actions(new.triggers[number])
        ]
        self.assertFalse(set(types) & set(TALK))
        self.assertGreater(types.count(CREATE[0]), 80)

    def test_enemy_money_untouched(self):
        ours = units_at_start("Protoss05")
        new = outcome(make(self.run_of("Protoss05", (2400, ours, [])), 2400)[0]).map
        enemy_pay = [
            action.target
            for trigger in new.triggers
            for action in actions(trigger)
            if action.type == SET_RESOURCES and not new.concerns_us(trigger, action)
        ]
        self.assertEqual(enemy_pay, [5000, 5000])

    def test_original_mission_unchanged(self):
        """A fixture of mission 5 of the original campaign stays the same, byte for byte."""
        ours = units_at_start("Protoss05", is_tassadar)
        chk, _ = make(self.run_of("Protoss05", (0, ours, []), (2400, ours, [])), 2400)
        self.assertEqual(hashlib.sha1(chk).hexdigest(), "cc5bc14270dc1439b650d3f6322162cd28579c05")

    def test_reinforcements_not_twice(self):
        """Brood War mission 5: a lot comes for each generator destroyed, and only once."""
        places = [
            place_of(unit)
            for unit in Map("XProtoss05").units
            if kind_of(unit) == GENERATOR and owner_of(unit) == 7
        ]
        ours = units_at_start("XProtoss05")
        # The lots are triggers 28 to 31; the first generator placed, at the top left, is not one of
        # the four that count
        for fallen, to_come in ((0, [1, 1, 1, 1]), (2, [0, 0, 1, 1]), (4, [0, 0, 0, 0])):
            gone = [[GENERATOR, *place] for place in places[1 : 1 + fallen]]
            run = self.run_of("XProtoss05", (0, ours, []), (2400, ours, gone))
            new = outcome(make(run, 2400)[0]).map
            comes = [
                int(any(action.type in CREATE for action in actions(trigger)))
                for trigger in new.triggers[28:32]
            ]
            self.assertEqual(comes, to_come, f"{fallen} fallen")

    def test_opening_money_on_a_countdown(self):
        """Terran mission 2 pays us once a countdown is at least nothing: our money takes the place
        of that.
        """
        ours = units_at_start("Terran02")
        chk, _ = make(self.run_of("Terran02", (2400, ours, [])), 2400)
        self.assertEqual(outcome(chk).pay, OUR_PAY)


class WalledIn(unittest.TestCase):
    def test_walled_in(self):
        """A Zealot inside a Nexus, and one in a pocket, are moved; one with room is not."""
        walk = [[True] * 256 for _ in range(256)]
        for offset in range(12):  # a wall around the pocket
            walk[100][100 + offset] = walk[111][100 + offset] = False
            walk[100 + offset][100] = walk[100 + offset][111] = False

        nexus = [NEXUS, 400, 400]
        inside, in_pocket, free = [ZEALOT, 400, 400], [ZEALOT, 848, 848], [ZEALOT, 1600, 1600]
        self.assertTrue(is_building(NEXUS))
        moved = unstick([nexus, inside, in_pocket, free], walk)
        self.assertEqual(moved, [ZEALOT, ZEALOT])
        self.assertEqual(free, [ZEALOT, 1600, 1600])
        self.assertTrue(abs(inside[1] - 400) > 60 or abs(inside[2] - 400) > 40)
        self.assertFalse(800 < in_pocket[1] < 890 and 800 < in_pocket[2] < 890)


if __name__ == "__main__":
    unittest.main(warnings="ignore")
