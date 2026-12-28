#!/usr/bin/env python3
"""Read a mission's own data into a brief, private/briefs/MISSION.json, that the bot plans from.

The brief holds the mission's goals, triggers, placed units and allowed units. play.py makes it
anew before each game.
"""

import argparse
import json
import os
import struct
from collections import namedtuple

import goals
import mapdata
import missions
from mapdata import (
    ACCUMULATE,
    ALL_PLAYERS,
    ALWAYS,
    AT_LEAST,
    AT_MOST,
    BRING,
    COMMAND,
    COMPARISONS,
    COMPUTER,
    COUNTDOWN,
    CREATE,
    CURRENT_PLAYER,
    DEATHS,
    DEFEAT,
    ELAPSED,
    EXACTLY,
    FIRST_BUILDING,
    FOES,
    FORCES,
    GIVE,
    HALLS,
    HUMAN,
    KILL,
    MOVE_PLACE,
    MOVE_UNIT,
    NEUTRAL,
    NON_ALLIED,
    OBJECTIVES,
    OPPONENTS,
    ORDER,
    RESCUABLE,
    RUN_AI_SCRIPT,
    RUN_AI_SCRIPT_AT,
    RUNS_FOR,
    SET,
    SET_ALLIANCE,
    SET_DOODAD,
    SET_RESOURCES,
    SET_SWITCH,
    SET_TIMER,
    START_LOCATION,
    SWITCH,
    TEXT,
    TILE,
    TRANSMISSION,
    UNIT_GROUPS,
    VICTORY,
)
from project import PRIVATE

# Names in the brief for the types of conditions and actions the bot knows
CONDITION_NAMES = {
    COUNTDOWN: "countdown",
    COMMAND: "command",
    BRING: "bring",
    ACCUMULATE: "accumulate",
    KILL: "kill",
    SWITCH: "switch",
    ELAPSED: "elapsed",
    OPPONENTS: "opponents",
    DEATHS: "deaths",
    ALWAYS: "always",
}
ACTION_NAMES = {
    VICTORY: "victory",
    DEFEAT: "defeat",
    TRANSMISSION: "transmission",
    TEXT: "text",
    **dict.fromkeys(CREATE, "create"),
    OBJECTIVES: "objectives",
    SET_SWITCH: "switch",
    RUN_AI_SCRIPT: "ai",
    RUN_AI_SCRIPT_AT: "ai",
    SET_RESOURCES: "resources",
    MOVE_PLACE: "move",
    MOVE_UNIT: "move",
    SET_DOODAD: "doodad",
    45: "create",
    ORDER: "give",
    GIVE: "give",
    SET_ALLIANCE: "alliance",
}
ACTIONS_WITH_UNITS = (*CREATE, MOVE_PLACE, MOVE_UNIT, SET_DOODAD, ORDER, GIVE)
RESCUE_SCRIPT = struct.unpack("<I", b"Rscu")[0]

# What shoots at the air, by unit number, and how far in tiles
AIR = {
    0: 5, 1: 7, 3: 8, 8: 5, 10: 6, 12: 6, 17: 8, 20: 5, 21: 5, 28: 6, 29: 6, 38: 5, 43: 3, 53: 6,
    56: 3, 66: 6, 68: 2, 70: 4, 71: 5, 72: 8, 78: 6, 104: 7, 124: 7, 125: 6, 144: 7, 162: 7,
}  # fmt: skip
# These fly out to meet what they see
AIR.update({unit: 10 for unit in (8, 12, 21, 28, 29, 43, 47, 55, 56, 70, 72)})

DOORS = range(203, 213)
HARMLESS = (35, 36, 41, 42)  # larvae, eggs, Drones, Overlords
FULL_HEALTH = {37: 35, 38: 80, 50: 60}  # Zergling, Hydralisk, Infested Terran

Unit = namedtuple("Unit", "player kind x y tile")


class Mission:
    """The parts of scenario.chk that the brief is made from."""

    def __init__(self, name):
        self.name = name
        self.sections = mapdata.sections(mapdata.scenario(name))
        self.owner = list(self.sections["OWNR"][:8])
        self.me = self.owner.index(HUMAN)
        self.foes = [player for player in range(8) if self.owner[player] == COMPUTER]
        self.places = {
            number: {"name": self.text(text), "box": box}
            for number, text, box in mapdata.places(self.sections)
        }
        self.units = self.read_units()
        rows = mapdata.split(self.sections["TRIG"], mapdata.TRIGGER_SIZE)
        self.triggers = [self.read_trigger(row) for row in rows]
        self.mine = [trigger for trigger in self.triggers if self.me in trigger["for"]]

    def text(self, number):
        return mapdata.string(self.sections, number).strip()

    def players(self, group):
        """The players a trigger means by a group."""
        if group < 12:
            return [group]
        if group == CURRENT_PLAYER:
            return [self.me]
        if group in (FOES, NON_ALLIED):
            return self.foes
        if group == ALL_PLAYERS:
            return [player for player in range(8) if self.owner[player]]
        if group in FORCES:
            return [
                player
                for player in range(8)
                if self.owner[player] and self.sections["FORC"][player] == group - FORCES[0]
            ]
        return []

    def read_units(self):
        units = []
        for row in mapdata.split(self.sections["UNIT"], mapdata.UNIT_SIZE):
            x, y, kind = struct.unpack_from("<3H", row, 4)
            if kind != START_LOCATION:
                tile = [x // TILE, y // TILE]
                units.append(Unit(row[16], kind, x, y, tile))
        return units

    def read_goals(self):
        """The ways to win, read back from the victory (goals.py)."""
        rows = mapdata.split(self.sections["TRIG"], mapdata.TRIGGER_SIZE)
        triggers = [self.raw_trigger(number, row) for number, row in enumerate(rows)]
        units = [(unit.player, unit.kind, *unit.tile) for unit in self.units]
        boxes = {number: place["box"] for number, place in self.places.items()}
        force = list(self.sections["FORC"][:8])
        return goals.Reading(self.me, self.owner, force, units, boxes, triggers), triggers

    def raw_trigger(self, number, row):
        """A trigger as goals.py reads it: every condition and action that is switched on."""
        runs_for = {player for player in range(12) if row[RUNS_FOR + player]}
        for group in (ALL_PLAYERS, *FORCES):
            if row[RUNS_FOR + group]:
                runs_for.update(self.players(group))
        current = self.me if self.me in runs_for else min(runs_for, default=self.me)
        conditions = [
            each._replace(
                place=each.place if each.type == BRING else goals.ANYWHERE,
                unit=UNIT_GROUPS.get(each.unit, each.unit),
            )
            for each in mapdata.conditions(row)
        ]
        actions = [
            each._replace(unit=UNIT_GROUPS.get(each.unit, each.unit))
            for each in mapdata.actions(row)
        ]
        return goals.Trigger(number, runs_for, current, conditions, actions)

    def read_trigger(self, row):
        runs_for = [player for player in range(8) if row[RUNS_FOR + player]]
        for group in (ALL_PLAYERS, *FORCES):
            if row[RUNS_FOR + group]:
                runs_for += self.players(group)
        return {
            "for": sorted(set(runs_for)),
            "if": [self.read_condition(each) for each in mapdata.conditions(row)],
            "then": [
                self.read_action(each) for each in mapdata.actions(row) if each.type in ACTION_NAMES
            ],
        }

    def read_condition(self, condition):
        kind = condition.type
        how = COMPARISONS.get(condition.compare, condition.compare)
        found = {"is": CONDITION_NAMES.get(kind, kind)}
        if kind in (COMMAND, BRING, KILL, DEATHS):
            found["players"] = self.players(condition.group)
            found["unit"] = UNIT_GROUPS.get(condition.unit, condition.unit)
            found["how"] = how
            found["n"] = condition.number
        if kind == BRING:
            found["at"] = self.places.get(condition.place)
        if kind == SWITCH:
            found["switch"] = condition.detail
            found["set"] = condition.compare == SET
        if kind == ELAPSED:
            found["how"] = how
            found["n"] = condition.number
        return found

    def read_action(self, action):
        found = {"do": ACTION_NAMES[action.type]}
        if action.type == OBJECTIVES:
            found["text"] = self.text(action.text)
        if action.type in ACTIONS_WITH_UNITS:
            found["unit"] = UNIT_GROUPS.get(action.unit, action.unit)
            found["at"] = self.places.get(action.place)
            found["players"] = self.players(action.group)
        if action.type == SET_SWITCH:
            found["switch"] = action.target
            found["to"] = action.number
        return found


def ends(mission, what):
    """The conditions of each trigger of ours that ends in "victory" or "defeat"."""
    return [
        trigger["if"]
        for trigger in mission.mine
        if any(action["do"] == what for action in trigger["then"])
    ]


def stops(mission, trigger):
    """A place worth visiting: our coming opens a door somewhere else, or gives us units."""
    boxes = [
        condition["at"]["box"]
        for condition in trigger["if"]
        if condition["is"] == "bring"
        and condition["players"] == [mission.me]
        and condition["unit"] in ("men", "any")
        and condition["how"] == "at least"
    ]
    if len(boxes) != 1:
        return []
    for action in trigger["then"]:
        if action["do"] == "create" and action["players"] == [mission.me]:
            return boxes
        if action["do"] == "doodad" and action["at"]["box"] != boxes[0]:
            return boxes
    return []


def deadline(mission, triggers):
    """Seconds until a countdown loses the mission, or None."""
    clocks = [
        action.time
        for trigger in triggers
        for action in trigger.actions
        if action.type == SET_TIMER and action.time
    ]
    loses_at_zero = any(
        condition.type == COUNTDOWN and condition.compare in (AT_MOST, EXACTLY)
        for trigger in losing(mission, triggers)
        for condition in trigger.conditions
    )
    return min(clocks) if clocks and loses_at_zero else None


def guarded(mission, reading, triggers):
    """Boxes where an enemy who reaches them loses us the mission."""
    return goals.unique(
        [
            mission.places[condition.place]["box"]
            for trigger in losing(mission, triggers)
            for condition in trigger.conditions
            if condition.type == BRING
            and condition.compare == AT_LEAST
            and condition.number > 0
            and condition.place in mission.places
            and condition.place != goals.ANYWHERE
            and mission.me not in reading.group(condition.group, trigger.current)
        ]
    )


def losing(mission, triggers):
    return [
        trigger
        for trigger in triggers
        if mission.me in trigger.runs_for
        and any(action.type == DEFEAT for action in trigger.actions)
    ]


def protected(lose):
    """The units whose loss loses the mission."""
    found = set()
    for conditions in lose:
        for condition in conditions:
            if not isinstance(condition.get("unit"), int):
                continue
            none_left = condition["how"] == "at most" and condition["n"] == 0
            if condition["is"] == "deaths" or (condition["is"] == "command" and none_left):
                found.add(condition["unit"])
        # "Exactly 0" of one kind, with nothing else that must also be gone: that one must live
        gone = [
            condition
            for condition in conditions
            if condition["is"] in ("command", "bring")
            and condition.get("how") in ("at most", "exactly")
            and condition["n"] == 0
        ]
        if len(gone) == 1 and gone[0]["how"] == "exactly":
            unit = gone[0]["unit"]
            if isinstance(unit, int) and not goals.counts_as_building(unit):
                found.add(unit)
    return sorted(found)


def wakes(mission):
    """Places where our coming starts a script of the enemy's, and how many units he has."""
    found = []
    for trigger in mission.triggers:
        if not any(action["do"] == "ai" for action in trigger["then"]):
            continue
        for player in trigger["for"]:
            if player not in mission.foes:
                continue
            count = sum(
                unit.player == player and unit.kind < FIRST_BUILDING for unit in mission.units
            )
            for condition in trigger["if"]:
                if (
                    condition["is"] == "bring"
                    and mission.me in condition["players"]
                    and condition["how"] == "at least"
                    and condition.get("at")
                ):
                    box = condition["at"]["box"]
                    found.append({"box": box, "player": player, "units": count})
    return found


def doors(mission):
    """Boxes of the doors that triggers open or close."""
    return sorted(
        {
            tuple(action["at"]["box"])
            for trigger in mission.triggers
            for action in trigger["then"]
            if action["do"] == "doodad" and action["unit"] in DOORS
        }
    )


def teleports(mission, reading, triggers):
    """Whoever of ours stands in one place is set down in another: [x1, y1, x2, y2, to x, to y]."""

    def mine(group, trigger):
        return mission.me in reading.group(group, trigger.current)

    return goals.unique(
        [
            [*mission.places[act.place]["box"], *goals.middle(mission.places[act.target]["box"])]
            for trigger in triggers
            for act in trigger.actions
            if act.type == MOVE_UNIT
            and act.place in mission.places
            and act.target in mission.places
            and act.place != act.target
            and mine(act.group, trigger)
            and any(
                condition.type == BRING
                and condition.place == act.place
                and mine(condition.group, trigger)
                for condition in trigger.conditions
            )
        ]
    )


def willing_neutrals(mission, triggers):
    """Neutral players whose people the script lets us rescue from the start (AI script "Rscu").

    Their bases become ours when we come.
    """
    return {
        player
        for trigger in triggers
        if not any(condition.type == SWITCH for condition in trigger.conditions)
        and any(
            action.type in (RUN_AI_SCRIPT, RUN_AI_SCRIPT_AT) and action.target == RESCUE_SCRIPT
            for action in trigger.actions
        )
        for player in trigger.runs_for
        if player < 8 and mission.owner[player] == NEUTRAL
    }


def brief(name):
    mission = Mission(name)
    win, lose = ends(mission, "victory"), ends(mission, "defeat")
    reading, triggers = mission.read_goals()
    plans, new_plans = goals.for_the_bot(reading.plans())
    # Players that the goals name are enemies too, even if no computer controls them
    wanted = {
        player
        for way in new_plans or plans
        for goal in way
        if goal["type"] == "destroy"
        for player in goal["players"]
        if player != mission.me
    }
    mission.foes = sorted({*mission.foes, *wanted})
    foes = [unit for unit in mission.units if unit.player in mission.foes]
    friends = [
        unit
        for unit in mission.units
        if unit.player < 8 and mission.owner[unit.player] == RESCUABLE
    ]
    halls = [unit for unit in mission.units if unit.kind in HALLS]
    willing = willing_neutrals(mission, triggers)
    found = {
        "mission": name,
        "me": mission.me,
        "goals": [
            action["text"].replace("\r\n", "\n")
            for trigger in mission.mine
            for action in trigger["then"]
            if action["do"] == "objectives"
        ],
        # A victory that asks nothing of us is one way, with no goals
        "plans": plans or ([[]] if win else []),
        "win": win,
        "lose": lose,
        "stops": [box for trigger in mission.mine for box in stops(mission, trigger)],
        "doors": doors(mission),
        "protect": protected(lose),
        "rescue": [
            {"unit": unit.kind, "tile": unit.tile}
            for unit in friends
            if not goals.counts_as_building(unit.kind)
        ],
        "rescueBases": [
            unit.tile
            for unit in halls
            if unit.player < 8
            and (mission.owner[unit.player] == RESCUABLE or unit.player in willing)
        ],
        "halls": [[unit.tile[0] - 2, unit.tile[1] - 1] for unit in halls],  # their top left tiles
        "startsWithBase": any(unit.player == mission.me for unit in halls),
        "antiAir": [[*unit.tile, AIR[unit.kind]] for unit in foes if unit.kind in AIR],
        "enemyBuildings": [
            {"player": unit.player, "unit": unit.kind, "tile": unit.tile}
            for unit in foes
            if goals.counts_as_building(unit.kind)
        ],
        # Enemy units that can move, where the map puts them, many of them buried: x, y in pixels,
        # unit, health (100: not looked up)
        "sleepers": [
            [unit.x, unit.y, unit.kind, FULL_HEALTH.get(unit.kind, 100)]
            for unit in foes
            if unit.kind < FIRST_BUILDING and unit.kind not in HARMLESS
        ],
        "wakes": wakes(mission),
        "triggers": mission.mine,
    }
    # Only where there is something to say: a Protoss brief without them keeps its hash, which
    # names a version
    if missions.race(name) != "Protoss":
        found["race"] = missions.race(name)
    if new_plans:
        found["newPlans"] = new_plans
    if seconds := deadline(mission, triggers):
        found["deadline"] = seconds
    if boxes := guarded(mission, reading, triggers):
        found["guard"] = boxes
    jumps = teleports(mission, reading, triggers)
    if jumps and not name.startswith("Protoss"):
        found["jumps"] = jumps
    return found


def save(found):
    path = f"{PRIVATE}/briefs/{found['mission']}.json"
    own = f"{path}.{os.getpid()}"  # games start side by side, and each makes the brief anew
    with open(own, "w") as file:
        json.dump(found, file, indent=1)
    os.replace(own, path)


def describe(found, everything):
    fields = [
        found["mission"],
        "base" if found["startsWithBase"] else "no base",
        f"| protect {found['protect']}",
        f"| rescue {len(found['rescue'])} {found['rescueBases']}",
        f"| enemy buildings {len(found['enemyBuildings'])}",
    ]
    print(*fields)
    if not everything:
        return
    for way in found["plans"]:
        goals = [
            f"{each['type']} {each.get('unit')} n={each.get('n', '')} box={each.get('box')} "
            f"at={each.get('tiles', [])[:4]}"
            for each in way
        ]
        print("   PLAN", " AND ".join(goals))
    for conditions in found["lose"]:
        print("   LOSE", json.dumps(conditions))


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument(
        "missions", nargs="*", metavar="MISSION", help="such as Protoss01; without any, all ten"
    )
    parser.add_argument("-v", action="store_true", help="also print the ways to win and to lose")
    return parser.parse_args()


def main():
    args = arguments()
    os.makedirs(f"{PRIVATE}/briefs", exist_ok=True)
    for mission in args.missions or [f"Protoss{number:02d}" for number in range(1, 11)]:
        found = brief(mission)
        save(found)
        describe(found, args.v)


if __name__ == "__main__":
    main()
