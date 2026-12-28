"""The rule that stops hopeless games, for trials.py and director.py. Its numbers are in
stop-rule.json, with others for missions that need them:

still     frames in which nothing changed and nobody went anywhere. Winners stood still for up to
          1440 frames, and a spell caster's full rest takes about 6000.
no_gain   with a base: frames without a larger army or a change in the enemy buildings we know.
          Winners: up to 2160.
no_hope   frames without a base, without workers or money for one, and with hardly any army.
frozen    seconds without a new progress line. The slowest winner took 40 for one. Such a game is
          stuck for reasons of its own, and says nothing about the bot.
"""

import json
import re
import statistics

import diagnose
import missions
from project import ROOT, read_json

RULES = read_json(f"{ROOT}/tools/stop-rule.json")
SNAPSHOT = re.compile(r"SNAPSHOT (\{.*\})")
# What the mission asks for at its present stage, as the bot logs it
STAGE = re.compile(r"^(\d+) \| .*CAMPAIGN stage \d+: (?!done)(.*)")
# Minerals for a new base
HALL_PRICE = {"Zerg": 300, "Terran": 400, "Protoss": 400}


def rule_for(mission):
    return {**RULES["default"], **RULES.get(mission.split("-")[0], {})}


class Watch:
    """Reads a log line by line. `why` is set at the first moment at which the game is hopeless."""

    def __init__(self, mission):
        self.rule = rule_for(mission)
        self.hall_price = HALL_PRICE[missions.race(mission)]
        self.why = None
        self.frame = 0

        self.state = None  # our units, supply, bases, the enemy's buildings and our goal
        self.middle = None  # of our army
        self.moved_at = 0  # when either of these last changed

        self.most_supply = 0
        self.foes = -1  # enemy buildings we know
        self.gained_at = 0  # when either of these last improved

        self.had_base = False
        self.homeless_since = None

    def feed(self, line):
        if stage := STAGE.search(line):
            self.read_stage(int(stage[1]), stage[2].split("; "))
        elif snapshot := SNAPSHOT.search(line):
            self.read_snapshot(snapshot[1])
        elif "CAMPAIGN at " in line:
            for sample in diagnose.Run.of(line + "\n").samples:
                self.read_progress(sample)

    def read_stage(self, frame, goals):
        """While the mission only wants us to hold out, an army that stands still does what it
        should.
        """
        waits = [int(found[1]) for goal in goals if (found := re.match(r"wait (\d+) s", goal))]
        if waits and len(waits) == len(goals):
            self.moved_at = self.gained_at = frame + 16 * max(waits)

    def read_snapshot(self, text):
        try:
            snapshot = json.loads(text)
        except ValueError:
            return
        at = diagnose.army_places(snapshot)
        if not at:
            return
        middle = (statistics.median(x for x, _ in at), statistics.median(y for _, y in at))
        if not self.middle or diagnose.apart(middle, self.middle) > 6:
            self.middle = middle
            self.moved_at = max(self.moved_at, snapshot["frame"])

    def read_progress(self, sample):
        self.frame = sample.frame
        goal = None if "Resting" in sample.status else sample.goal
        state = (sample.units, sample.supply, sample.bases, sample.foes, goal)
        if state != self.state:
            self.state = state
            self.moved_at = max(self.moved_at, sample.frame)
        if sample.supply > self.most_supply or sample.foes != self.foes:
            self.most_supply = max(self.most_supply, sample.supply)
            self.foes = sample.foes
            self.gained_at = max(self.gained_at, sample.frame)
        if sample.bases:
            self.had_base = True

        if not self.is_beaten(sample):
            self.homeless_since = None
        elif self.homeless_since is None:
            self.homeless_since = sample.frame
        self.why = self.why or self.judge(sample)

    def is_beaten(self, sample):
        """No base any more, no way to build one, and hardly any army."""
        fighters = sum(
            count * diagnose.WEIGHT.get(unit, 1)
            for unit, count in sample.units.items()
            if unit not in diagnose.NOT_ARMY and not unit.startswith("Hero")
        )
        cannot_rebuild = not sample.workers or sample.minerals < self.hall_price
        return self.had_base and not sample.bases and cannot_rebuild and fighters <= 3

    def judge(self, sample):
        frame = sample.frame
        if frame - self.moved_at >= self.rule["still"]:
            return f"nothing changed since frame {self.moved_at}"
        if sample.bases and sample.supply < 190:
            if frame - self.gained_at >= self.rule["no_gain"]:
                return f"no gain since frame {self.gained_at}"
        if self.homeless_since is not None:
            if frame - self.homeless_since >= self.rule["no_hope"]:
                return f"no base, no army and no way to rebuild since frame {self.homeless_since}"
        return None
