#!/usr/bin/env python3
"""Checks diagnose.py and watch.py on small made-up logs. No game is needed."""

import json
import unittest

import support  # noqa: F401

# isort: split
from diagnose import Run, likely, warnings
from stop_rule import Watch
from watch import news

LINE_EVERY = 240  # frames between two progress lines

# A mission that is won by destroying one building, and that Tassadar must survive
DESTROY = {
    "plans": [[{"type": "destroy", "unit": 151, "tiles": [[83, 55]]}]],
    "protect": [79],
}


def log_line(frame, text):
    return f"{frame} | 0:00 | DEBUG | {text}"


def progress(
    frame,
    minerals=50,
    supply=20,
    room=200,
    bases=1,
    workers=21,
    units="Dragoon 9, Zealot 5",
    foes=0,
    goal=None,
    status="MissionPlanner Army14",
):
    """A progress line as the bot logs it."""
    target = f"Some([{goal[0]}, {goal[1]}]) pressing on" if goal else "None "
    return log_line(
        frame,
        f"CAMPAIGN at {frame} (83 fps): {minerals}m 0g supply {supply}/{room} bases {bases} "
        f"workers {workers} | {units} | enemy units seen 9 buildings {foes} | goal {target} | "
        f"{status}",
    )


def snapshot(frame, ours=(), gone=()):
    what = {"frame": frame, "minerals": 0, "gas": 0, "ours": list(ours), "gone": list(gone)}
    return log_line(frame, "SNAPSHOT " + json.dumps(what))


def every_line(last, make):
    """The progress lines of a game up to this frame, each made by `make` from its frame."""
    return [make(frame) for frame in range(0, last + 1, LINE_EVERY)]


def run_of(lines, brief=None):
    return Run.of("\n".join(lines) + "\n", "Protoss05-lift", brief)


def found(lines, brief=None):
    """The first frame of each kind of warning in this log."""
    return {warning.kind: warning.frame for warning, _ in warnings(run_of(lines, brief))}


class Economy(unittest.TestCase):
    def test_growing_economy_is_quiet(self):
        def growing(frame):
            return progress(
                frame,
                minerals=100 + frame % 700,
                supply=20 + frame // 240,
                workers=4 + frame // 480,
            )

        self.assertEqual(found(every_line(9600, growing)), {})

    def test_frozen_economy(self):
        lines = every_line(4800, lambda frame: progress(frame, minerals=frame // 6, workers=5))
        got = found(lines)
        self.assertEqual(got["economy"], 1920)
        self.assertLessEqual(got["workers"], 2880)

    def test_flat_but_rich_from_the_start(self):
        lines = every_line(2400, lambda frame: progress(frame, minerals=420 - frame % 480 // 10))
        self.assertIn("economy", found(lines))

    def test_full_supply_is_no_stall(self):
        lines = every_line(4800, lambda frame: progress(frame, minerals=frame, supply=199))
        self.assertEqual(found(lines), {})

    def test_no_base_is_no_stall(self):
        lines = every_line(4800, lambda frame: progress(frame, minerals=400, bases=0, workers=0))
        self.assertEqual(found(lines), {})

    def test_flat_supply_from_fighting_is_no_stall(self):
        def fighting(frame):
            dragoons = 9 - frame // 240 % 2 * 2
            return progress(frame, minerals=frame // 6, units=f"Dragoon {dragoons}, Zealot 5")

        self.assertNotIn("economy", found(every_line(4800, fighting)))


class Goals(unittest.TestCase):
    def test_no_path(self):
        path = log_line(25, "CAMPAIGN path to bring [109, 108]: NO GROUND PATH")
        lift = "MissionPlanner Airlift: 0 ashore, 5 waiting"
        self.assertEqual(found([progress(0), path, progress(240)]), {"no path": 25})
        # Too early to know whether an airlift is planned
        self.assertEqual(found([progress(0), path]), {})
        self.assertEqual(found([progress(0), path, progress(240, status=lift)]), {})
        to_friend = path.replace("bring", "friend 196")
        self.assertEqual(found([progress(0), to_friend, progress(240)]), {})

    def test_flipping(self):
        def between(goals, units=None):
            def line(frame):
                troops = units or f"Zealot {frame // 240 + 9}"
                return progress(frame, goal=goals[frame // 960], units=troops)

            return every_line(2160, line)

        far = [(110, 122), (114, 47), (110, 122)]
        self.assertEqual(found(between(far)), {"flipping": 1920})
        near = [(38, 44), (30, 55), (38, 44)]
        self.assertEqual(found(between(near, "Dragoon 9, Zealot 5")), {})

    def test_resting_is_no_flip(self):
        def line(frame):
            if frame // 480 % 2:
                return progress(frame, goal=(9, 9), status="MissionPlanner Resting")
            return progress(frame, goal=(90, 90), status="MissionPlanner")

        self.assertEqual(found(every_line(2160, line)), {})

    def test_stuck(self):
        lines = every_line(3600, lambda frame: progress(frame, bases=0, goal=(20, 18)))
        self.assertEqual(found(lines), {"stuck": 2880})

    def test_stuck_by_position(self):
        def play(x_at):
            lines = []
            for frame in range(0, 4801, LINE_EVERY):
                units = f"Zealot {frame // 240 + 9}"
                lines.append(progress(frame, units=units, goal=(100, 10)))
                if frame % 2400 == 0:
                    lines.append(snapshot(frame, [[65, x_at(frame), 320, 100, 100, 0]]))
            return lines

        self.assertEqual(found(play(lambda frame: 640)), {"stuck": 4800})
        self.assertEqual(found(play(lambda frame: 640 + frame // 4)), {})

    def test_dead_target_from_snapshot(self):
        gone = [[151, 83 * 32 + 16, 55 * 32]]
        lines = [progress(0), snapshot(2400, gone=gone), progress(2400), progress(3600)]
        self.assertEqual(found(lines, DESTROY), {"dead target": 3600})
        won = [*lines[:-1], log_line(2500, "Game ended in victory")]
        self.assertEqual(found(won, DESTROY), {})
        another_building = [line.replace("[151", "[143") for line in lines]
        self.assertEqual(found(another_building, DESTROY), {})

    def test_dead_target_without_snapshot(self):
        def line(frame):
            goal = (83, 55) if frame < 720 else (77, 28)
            return progress(frame, goal=goal, units=f"Zealot {frame // 240 + 9}")

        self.assertEqual(found(every_line(2400, line), DESTROY), {"dead target": 1920})


class Fighting(unittest.TestCase):
    def test_losses(self):
        lines = every_line(
            2400, lambda frame: progress(frame, units=f"Dragoon {20 - frame // 240}")
        )
        ((warning, _),) = warnings(run_of(lines))
        self.assertEqual((warning.kind, warning.frame), ("losses", 1920))
        self.assertIn("trickle", warning.text)

    def test_zerg_army_in_zealots(self):
        def eggs(frame):
            left = 12 - frame // 240
            units = f"Hydralisk 20, Larva {left}, Egg {left}, Overlord {left}"
            return progress(frame, supply=20 + frame // 240, units=units)

        self.assertEqual(found(every_line(2400, eggs)), {})

        def lings(frame):  # seven Zealots' worth
            return progress(frame, units=f"Zergling {28 - 2 * (frame // 240)}")

        self.assertEqual(found(every_line(2400, lings)), {})

        def hydralisks(frame):
            return progress(frame, units=f"Hydralisk {40 - 2 * (frame // 240)}")

        self.assertIn("losses", found(every_line(2400, hydralisks)))

    def test_stop_rule_by_race(self):
        def why(mission, lines):
            watch = Watch(mission)
            for line in lines:
                watch.feed(line)
            return watch.why

        def homeless(frame):
            return progress(frame, minerals=320, bases=0, workers=3, units="Zealot 1")

        lines = [progress(0), *[homeless(frame) for frame in range(240, 1921, 240)]]
        self.assertIsNone(why("Zerg01", lines))
        self.assertIn("no base", why("Protoss05", lines))

        still = every_line(14400, progress)
        self.assertIn("nothing changed", why("XProtoss08", still))
        waiting = log_line(24, "CAMPAIGN stage 2: wait 900 s")
        self.assertIsNone(why("XProtoss08", [waiting, *still]))
        both = log_line(24, "CAMPAIGN stage 2: wait 900 s; destroy 7")
        self.assertIn("nothing changed", why("XProtoss08", [both, *still]))

    def test_party_and_hero(self):
        lines = [
            progress(0, bases=0, units="Hero Tassadar 1, Zealot 2"),
            progress(240, bases=0, units="Hero Tassadar 1, Zealot 1"),
            progress(480, bases=0, units="Zealot 1"),
            log_line(500, "Game ended in defeat"),
        ]
        self.assertEqual(found(lines, DESTROY), {"party": 240, "hero": 480})
        run = run_of(lines, DESTROY)
        self.assertEqual(likely(run, warnings(run)), "protected hero lost")

    def test_airlift(self):
        def lift(waiting, ashore=0):
            def line(frame):
                return progress(
                    frame,
                    supply=20 + frame // 240,
                    units=f"Shuttle 1, Zealot {waiting}",
                    status=f"MissionPlanner Airlift: {ashore} ashore, {waiting} waiting",
                )

            return found(every_line(7200, line))

        self.assertEqual(lift(20), {"airlift": 2400})
        self.assertEqual(lift(5), {"airlift": 6000})
        self.assertEqual(lift(20, ashore=8), {})


class Queue(unittest.TestCase):
    @staticmethod
    def reports(text):
        """Three reports running of what the bot means to build. # stands for the frame."""
        return [
            log_line(frame, "CAMPAIGN next: " + text.replace("#", str(frame)))
            for frame in (1200, 2400, 3600)
        ]

    def assert_stuck(self, text):
        self.assertEqual(found(self.reports(text)), {"queue": 3600})

    def assert_quiet(self, text):
        self.assertEqual(found(self.reports(text)), {})

    def test_due_but_never_started(self):
        self.assert_stuck(
            "Buildable 1 Robotics Facility in 0, Buildable 9 Zealot in 240 | cannot yet: "
        )
        self.assert_stuck(
            "Buildable 1 Pylon @ Req: Width(2) Base(? Our base Lahore, Tunisia [25, 21]) ) in 0, "
            "Buildable 1 Probe in 9 | cannot yet: "
        )

    def test_refused(self):
        self.assert_stuck(
            "Buildable 9 Zealot in 240 | cannot yet: Buildable 1 Shuttle MissingProducer"
        )
        lines = self.reports(
            " | cannot yet: Buildable 1 Shuttle MissingProducer, Buildable 6 Gateway StealsMinerals"
        )
        warning, _ = warnings(run_of(lines))[0]
        self.assertIn("frame 1200: 1 Shuttle refused: MissingProducer", warning.text)

    def test_usual_waiting(self):
        self.assert_quiet(" | cannot yet: ")
        self.assert_quiet(
            "Buildable # Zealot in 0, Buildable 1 Nexus in 90 "
            "| cannot yet: Buildable 6 Gateway StealsMinerals"
        )
        self.assert_quiet(
            "Buildable 2 Zealot (Our Zealot #29 1/100 (60/60) [6, 1](1, 5)) in 0 "
            "| cannot yet: Buildable Ground Armor lvl 1 MissingProducer"
        )


class Logs(unittest.TestCase):
    def test_exceptions(self):
        def crash(frame, why):
            return [
                f"{frame} | 0:00 | ERROR | An exception was thrown on frame {frame}",
                f"{frame} | 0:00 | ERROR | IllegalStateException",
                why,
                "x.y(): 13",
            ]

        harmless = "At least one starting location was not assigned to a base."
        self.assertEqual(found(crash(0, harmless)), {})
        self.assertEqual(found(crash(3367, "")), {"exception": 3367})

    def test_line_still_being_written(self):
        whole = progress(240, minerals=77)
        run = Run.of(progress(0) + "\n" + whole)  # without the newline at its end
        self.assertEqual(len(run.samples), 1)
        broken = [whole[:90], 'x SNAPSHOT {"frame":2400,"mine', "CAMPAIGN next: "]
        self.assertEqual(len(run_of([progress(0), *broken]).samples), 1)

    def test_no_log(self):
        self.assertEqual(warnings(Run("/nonexistent/run")), [])
        self.assertEqual(warnings(Run.of("")), [])

    def test_goal_with_aggression(self):
        line = progress(0).replace("None  |", "None aggression 1.0 |")
        self.assertIn("aggression", line)
        self.assertIsNone(run_of([line]).samples[0].goal)

    def test_watching_repeats_nothing_and_agrees_with_the_end(self):
        def line(frame):
            goal = (20, 18) if frame > 4000 else None
            return progress(frame, minerals=frame // 6, workers=5, goal=goal)

        lines = every_line(9600, line)
        told, said = set(), []
        for count in range(len(lines) + 1):
            said += news(run_of(lines[:count]), told)
        self.assertEqual(sorted(said), sorted(news(run_of(lines), set())))
        self.assertEqual(len(said), 3)


if __name__ == "__main__":
    unittest.main()
