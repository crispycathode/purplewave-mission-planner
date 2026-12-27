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

import mapdata
from mapdata import (
    ALWAYS,
    BRING,
    COMMAND,
    COMPUTER,
    CREATE,
    DEATHS,
    ELAPSED,
    FORCES,
    HALLS,
    HUMAN,
    RESCUABLE,
    ROOT,
    RUNS_FOR,
    SET,
    SET_SWITCH,
    START_LOCATION,
    SWITCH,
    TILE,
    is_building,
)

# Names in the brief for the types of conditions and actions the bot knows
CONDITION_NAMES = {
    1: "countdown",
    COMMAND: "command",
    BRING: "bring",
    4: "accumulate",
    5: "kill",
    SWITCH: "switch",
    ELAPSED: "elapsed",
    14: "opponents",
    DEATHS: "deaths",
    ALWAYS: "always",
}
KILL = 5
OBJECTIVES = 12
ACTION_NAMES = {
    1: "victory",
    2: "defeat",
    7: "transmission",
    9: "text",
    11: "create",
    OBJECTIVES: "objectives",
    SET_SWITCH: "switch",
    15: "ai",
    16: "ai",
    26: "resources",
    38: "move",
    39: "move",
    42: "doodad",
    44: "create",
    45: "create",
    46: "give",
    48: "give",
    57: "alliance",
}
ACTIONS_WITH_UNITS = (*CREATE, 38, 39, 42, 46, 48)
COMPARISONS = {0: "at least", 1: "at most", 10: "exactly"}
UNIT_GROUPS = {229: "any", 230: "men", 231: "buildings", 232: "factories"}
SWITCH_ON = 4  # what the action "switch" does

# What shoots at the air, and how far in tiles
AIR = {
    0: 5, 1: 7, 3: 8, 8: 5, 10: 6, 12: 6, 17: 8, 20: 5, 21: 5, 28: 6, 29: 6, 38: 5, 43: 3, 53: 6,
    56: 3, 66: 6, 68: 2, 70: 4, 71: 5, 72: 8, 78: 6, 104: 7, 124: 7, 125: 6, 144: 7, 162: 7,
}  # fmt: skip
# These fly out to meet what they see
AIR.update({unit: 10 for unit in (8, 12, 21, 28, 29, 43, 47, 55, 56, 70, 72)})

DOORS = range(203, 213)
FIRST_BUILDING = 106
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
        if group == 13:  # the current player
            return [self.me]
        if group == 14:
            return self.foes
        if group == 17:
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

    def read_trigger(self, row):
        runs_for = [player for player in range(8) if row[RUNS_FOR + player]]
        for group in (17, *FORCES):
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


def ways_to_set(mission, switch):
    """The conditions of each trigger of ours that sets this switch, except by waiting."""
    ways = []
    for trigger in mission.mine:
        sets_it = any(
            action["do"] == "switch" and action["switch"] == switch and action["to"] == SWITCH_ON
            for action in trigger["then"]
        )
        if sets_it and not any(each["is"] == "elapsed" for each in trigger["if"]):
            ways.append(trigger["if"])
    return ways


def resolve(mission, conditions):
    """The ways to meet these conditions, each a list of conditions.

    A switch is replaced by what sets it. Several ways to set it become alternatives.
    """
    found = [[]]
    for condition in conditions:
        ways = []
        if condition["is"] == "switch" and condition["set"]:
            ways = ways_to_set(mission, condition["switch"])
        found = [so_far + way for so_far in found for way in ways or [[condition]]]
    return found


def goal(mission, condition):
    """What we have to do to meet a condition."""
    foes = [player for player in condition.get("players", []) if player in mission.foes]
    kind = condition["is"]
    if kind in ("command", "bring") and foes:
        if condition["how"] == "at most" and condition["n"] == 0:
            return destroy(mission, condition, foes)
    if kind == "bring":
        return {
            "type": "bring",
            "unit": condition["unit"],
            "n": condition["n"],
            "box": condition["at"]["box"],
        }
    if kind == "command" and condition["how"] == "at least":
        tiles = [
            unit.tile
            for unit in mission.units
            if unit.kind == condition["unit"] and unit.player != mission.me
        ]
        return {"type": "rescue", "unit": condition["unit"], "tiles": tiles}
    return {"type": "unknown", "condition": condition}


def destroy(mission, condition, foes):
    wanted = condition["unit"]
    box = condition["at"]["box"] if condition.get("at") else None

    def is_target(unit):
        if unit.player not in foes:
            return False
        if unit.kind != wanted and not (wanted == "buildings" and is_building(unit.kind)):
            return False
        x, y = unit.tile
        return box is None or (box[0] <= x <= box[2] and box[1] <= y <= box[3])

    tiles = [unit.tile for unit in mission.units if is_target(unit)]
    found = {"type": "destroy", "unit": wanted, "players": foes, "tiles": tiles}
    if box:
        found["box"] = box
    return found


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


def brief(name):
    mission = Mission(name)
    win, lose = ends(mission, "victory"), ends(mission, "defeat")
    foes = [unit for unit in mission.units if unit.player in mission.foes]
    friends = [
        unit
        for unit in mission.units
        if unit.player < 8 and mission.owner[unit.player] == RESCUABLE
    ]
    halls = [unit for unit in mission.units if unit.kind in HALLS]
    return {
        "mission": name,
        "me": mission.me,
        "goals": [
            action["text"].replace("\r\n", "\n")
            for trigger in mission.mine
            for action in trigger["then"]
            if action["do"] == "objectives"
        ],
        "plans": [
            [goal(mission, condition) for condition in way]
            for conditions in win
            for way in resolve(mission, conditions)
        ],
        "win": win,
        "lose": lose,
        "stops": [box for trigger in mission.mine for box in stops(mission, trigger)],
        "doors": doors(mission),
        "protect": protected(lose),
        "rescue": [
            {"unit": unit.kind, "tile": unit.tile} for unit in friends if not is_building(unit.kind)
        ],
        "rescueBases": [unit.tile for unit in friends if unit.kind in HALLS],
        "halls": [[unit.tile[0] - 2, unit.tile[1] - 1] for unit in halls],  # their top left tiles
        "startsWithBase": any(unit.player == mission.me for unit in halls),
        "antiAir": [[*unit.tile, AIR[unit.kind]] for unit in foes if unit.kind in AIR],
        "enemyBuildings": [
            {"player": unit.player, "unit": unit.kind, "tile": unit.tile}
            for unit in foes
            if is_building(unit.kind)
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


def save(found):
    path = f"{ROOT}/private/briefs/{found['mission']}.json"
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
    os.makedirs(f"{ROOT}/private/briefs", exist_ok=True)
    for mission in args.missions or [f"Protoss{number:02d}" for number in range(1, 11)]:
        found = brief(mission)
        save(found)
        describe(found, args.v)


if __name__ == "__main__":
    main()
