#!/usr/bin/env python3
"""Checks tools/missions.py and import_missions.py. No game, maps or Docker is needed."""

import os
import tempfile
import unittest
from unittest import mock

import support  # noqa: F401

# isort: split
import import_missions
import missions
import project


class Names(unittest.TestCase):
    def test_all_the_names(self):
        sizes = {campaign: len(names) for campaign, names in missions.CAMPAIGNS.items()}
        wanted = {"Protoss": 10, "Terran": 10, "Zerg": 10, "XProtoss": 8, "XTerran": 9}
        others = {"XZerg": 15, "XBonus": 1, "TerranTutorial": 1}
        self.assertEqual(sizes, {**wanted, **others})
        self.assertEqual(len(set(missions.NAMES)), 64)
        for name in ("Protoss01", "Terran10", "Zerg10", "XTerran05a", "XZerg04f", "XBonus"):
            self.assertIn(name, missions.NAMES)
        for name in ("XTerran05", "XZerg04"):
            self.assertNotIn(name, missions.NAMES)

    def test_race_and_extension(self):
        for name, race, extension in (
            ("Protoss05", "Protoss", "scm"),
            ("Protoss05-lift", "Protoss", "scm"),
            ("tutorial", "Protoss", "scm"),
            ("Terran02", "Terran", "scm"),
            ("ZergTutorial", "Zerg", "scm"),
            ("TerranTutorial", "Terran", "scm"),
            ("XProtoss01", "Protoss", "scx"),
            ("XTerran05a", "Terran", "scx"),
            ("XZerg04c-2400", "Zerg", "scx"),
            ("XBonus", "Protoss", "scx"),
        ):
            self.assertEqual((missions.race(name), missions.extension(name)), (race, extension))

    def test_words_and_tags(self):
        names = [missions.full(word) for word in ("6", "10", "XTerran05b")]
        self.assertEqual(names, ["Protoss06", "Protoss10", "XTerran05b"])
        self.assertEqual(
            [missions.tag(name) for name in ("Protoss06", "Zerg06")], ["p06", "Zerg06"]
        )

    def test_where_maps_are(self):
        with tempfile.TemporaryDirectory() as folder:
            with mock.patch.object(project, "PRIVATE", folder):
                self.assertEqual(missions.map_file("Zerg01"), f"{folder}/maps/Zerg01.scm")
                for file in ("maps2/XZerg01.scx", "chk2/XZerg01/staredit/scenario.chk"):
                    os.makedirs(os.path.dirname(f"{folder}/{file}"), exist_ok=True)
                    with open(f"{folder}/{file}", "w"):
                        pass
                self.assertEqual(missions.map_file("XZerg01"), f"{folder}/maps2/XZerg01.scx")
                scenario = f"{folder}/chk2/XZerg01/staredit/scenario.chk"
                self.assertEqual(missions.scenario_file("XZerg01"), scenario)


class Import(unittest.TestCase):
    def folders_of(self, folder, campaign, names):
        for name in names:
            path = f"{folder}/{campaign}/{name}/staredit"
            os.makedirs(path)
            with open(f"{path}/scenario.chk", "w"):
                pass

    def test_every_mission_gets_the_file_that_the_campaign_plays(self):
        files = {
            "protoss": missions.numbered("protoss", 1, 10),
            "Terran": [*missions.numbered("Terran", 1, 12), "tutorial"],
            "zerg": missions.numbered("zerg", 1, 10),
            "EXPProtoss": missions.numbered("Protoss", 1, 8),
            "EXPTerran": [*missions.numbered("Terran", 1, 4), "Terran05a", "terran05b"]
            + missions.numbered("Terran", 6, 8),
            "EXPZerg": [*missions.numbered("Zerg", 1, 3), *(f"Zerg04{part}" for part in "abcdef")]
            + [*missions.numbered("Zerg", 5, 10), "Bonus"],
        }
        with tempfile.TemporaryDirectory() as folder:
            for campaign, names in files.items():
                self.folders_of(folder, campaign, names)
            found = import_missions.missions(folder)

        self.assertEqual(set(found), set(missions.NAMES))
        came_from = {name: path.split("/")[-3] for name, path in found.items()}
        for number, file in enumerate((1, 2, 3, 4, 5, 6, 8, 9, 11, 12), 1):
            self.assertEqual(came_from[f"Terran{number:02d}"], f"Terran{file:02d}")
        for number in range(1, 9):  # Brood War's numbers are those of its missions
            if number != 5:
                self.assertEqual(came_from[f"XTerran{number:02d}"], f"Terran{number:02d}")


if __name__ == "__main__":
    unittest.main()
