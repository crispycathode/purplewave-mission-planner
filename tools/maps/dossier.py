#!/usr/bin/env python3
"""Write a summary of a mission, for people to read, to private/dossiers/MISSION.md.

It says who is on the map, what the triggers do, what guards the goals, and which ways lead there.
Places are in tiles. The ways on foot need a walk map, which the bot logs in every game, so play
the mission once before.

The part from "## Approaches" to "## Map data" is for your own notes and is kept. All else is
written anew each time.
"""

import argparse
import glob
import heapq
import os
import re
import struct
from collections import Counter, namedtuple

import mapdata
import missions
from brief import AIR, brief
from mapdata import (
    ALL_PLAYERS,
    ALLIES,
    ANY_UNIT,
    AT_LEAST,
    BUILDINGS,
    CELLS,
    COMPARISONS,
    COMPUTER,
    CREATE,
    CURRENT_PLAYER,
    DEFEAT,
    FACTORIES,
    FOES,
    FORCES,
    HALLS,
    HUMAN,
    MEN,
    MINERALS,
    NEUTRAL_PLAYERS,
    NON_ALLIED,
    OBJECTIVES,
    PRESERVE,
    RESCUABLE,
    RUN_AI_SCRIPT,
    RUN_AI_SCRIPT_AT,
    RUNS_FOR,
    SET,
    START_LOCATION,
    TEXT,
    TILE,
    VICTORY,
    WAIT,
    is_building,
)
from project import PRIVATE, ROOT, read_json

BWAPI = f"{ROOT}/bot/3rdparty/jbwapi/src/main/java/bwapi"
NEIGHBOURS = ((1, 0), (-1, 0), (0, 1), (0, -1), (1, 1), (1, -1), (-1, 1), (-1, -1))

NOTES, DATA = "## Approaches", "## Map data"  # headings of the two halves


def names(file):
    """Names by the game's own numbers, from BWAPI's source."""
    with open(f"{BWAPI}/{file}") as source:
        entries = re.findall(r"^\s+([A-Z]\w+)\((\d+)\)", source.read(), re.M)
    found = {}
    for name, number in entries:
        for prefix in ("Terran_", "Zerg_", "Protoss_", "Hero_", "Special_"):
            name = name.replace(prefix, "")
        found[int(number)] = name.replace("_", " ")
    return found


UNIT = names("UnitType.java")
TECH = names("TechType.java")
UPGRADE = names("UpgradeType.java")
UNIT.update(
    {
        START_LOCATION: "start",
        228: "none",
        ANY_UNIT: "any unit",
        MEN: "men",
        BUILDINGS: "buildings",
        FACTORIES: "factories",
    }
)
# The number of each name; of several units with one name, the lowest
KINDS = {name: kind for kind, name in reversed(UNIT.items())}

GAS = (188, 110, 149, 157)  # a geyser, and each race's building on one

# What shoots at the ground, by unit number, and how far in tiles
GROUND = {
    0: 4, 1: 7, 2: 5, 3: 6, 5: 7, 7: 1, 8: 5, 10: 6, 12: 6, 16: 7, 17: 6, 19: 5, 20: 5, 21: 5,
    23: 12, 25: 12, 28: 6, 29: 6, 30: 12, 32: 2, 37: 1, 38: 4, 39: 1, 43: 3, 44: 8, 48: 1, 50: 1,
    51: 1, 53: 5, 54: 1, 56: 3, 61: 1, 64: 1, 65: 1, 66: 4, 67: 2, 68: 2, 70: 4, 71: 5, 72: 8,
    73: 1, 74: 1, 76: 2, 77: 1, 78: 6, 79: 3, 80: 4, 81: 1, 82: 8, 83: 8, 86: 5, 88: 4, 98: 5,
    99: 4, 100: 8, 102: 6, 103: 6, 104: 6, 146: 7, 162: 7, 203: 6, 204: 6, 205: 1, 206: 1, 207: 6,
    208: 6, 209: 6, 210: 1,
}  # fmt: skip
# For the ways by air, the real reach of units for which the brief says how far they fly out
AIR_REACH = {**AIR, 8: 5, 12: 6, 21: 5, 28: 6, 29: 6, 43: 3, 47: 3, 55: 3, 56: 3, 70: 4, 72: 8}
DETECTORS = {9, 22, 42, 57, 84, 124, 144, 162}
DEFENCE = (124, 125, 144, 146, 162, 203, 204, 207, 208)

# What each race can make, research and upgrade, for the list of what a mission does not allow
MAKES = {
    "Protoss": [*range(60, 74), 83, 84, *range(154, 161), *range(162, 168), *range(169, 173)],
    "Terran": [0, 1, 2, 3, 5, 7, 8, 9, 11, 12, 14, 32, 34, 58, *range(106, 126)],
    "Zerg": [37, 38, 39, *range(41, 48), 62, 103, *range(131, 144), 146, 149],
}
BROOD_WAR_UNITS = {34, 58, 62, 103}  # not to be named on a map of the original game
TECHS = {
    "Protoss": (19, 20, 21, 22, 25, 27, 28, 29, 31),
    "Terran": (*range(11), 24, 30),
    "Zerg": (*range(11, 19), 32),
}
UPGRADES = {
    "Protoss": (5, 6, 13, 14, 15, *range(33, 45), 47, 49),
    "Terran": (0, 1, 2, 7, 8, 9, 16, 17, 19, 20, 21, 22, 23, 51, 54),
    "Zerg": (3, 4, 10, 11, 12, *range(24, 33), 52, 53),
}
WORKERS = {7: "Terran", 41: "Zerg", 64: "Protoss"}  # a worker among our units: we play its race too

AI_SCRIPTS = {
    "Suic": "send all its units on suicide missions",
    "Rscu": "become rescuable",
    "VluA": "vision",
    "JYDg": "junk yard dog",
}
PLAYER_GROUPS = {
    CURRENT_PLAYER: "current player",
    FOES: "foes",
    ALLIES: "allies",
    NEUTRAL_PLAYERS: "neutral players",
    ALL_PLAYERS: "all players",
    NON_ALLIED: "non-allied victors",
}

Unit = namedtuple("Unit", "kind x y player resource")
Trigger = namedtuple("Trigger", "runs_for conditions actions repeats ours")


class Mission:
    """The parts of a mission's own file that the summary is made from."""

    def __init__(self, name):
        self.name = name
        self.sections = mapdata.sections(mapdata.scenario(name))
        self.owner = list(self.sections["OWNR"][:12])
        self.me = self.owner.index(HUMAN)
        self.force = list(self.sections["FORC"][:8])
        self.size = struct.unpack("<HH", self.sections["DIM "])
        self.places = {
            number: (self.text(text) or f"place {number}", box)
            for number, text, box in mapdata.places(self.sections)
        }

        units = [
            self.read_unit(row) for row in mapdata.split(self.sections["UNIT"], mapdata.UNIT_SIZE)
        ]
        self.units = [unit for unit in units if unit.kind != START_LOCATION]
        starts = (
            (unit.x, unit.y)
            for unit in units
            if unit.kind == START_LOCATION and unit.player == self.me
        )
        self.home = next(starts, (0, 0))
        self.ours = [unit for unit in self.units if unit.player == self.me]
        self.foes = [unit for unit in self.units if self.is_foe(unit.player)]

        self.walk = newest_walk_map(name)  # None if no game of the mission was played
        self.triggers = [
            self.read_trigger(row)
            for row in mapdata.split(self.sections["TRIG"], mapdata.TRIGGER_SIZE)
        ]

    @staticmethod
    def read_unit(row):
        x, y, kind = struct.unpack_from("<3H", row, 4)
        (resource,) = struct.unpack_from("<I", row, 20)
        return Unit(kind, x / TILE, y / TILE, row[16], resource)

    def text(self, number):
        text = mapdata.string(self.sections, number)
        return re.sub(r"[\x00-\x1f]+", " ", text).strip()

    def is_friend(self, player):
        return player < 8 and self.owner[player] == RESCUABLE

    def is_foe(self, player):
        return player < 8 and self.owner[player] == COMPUTER

    def who(self, group):
        """The players a trigger means by a group, in words."""
        if group < 12:
            return f"P{group + 1}" + (" (us)" if group == self.me else "")
        if group in FORCES:
            force = group - FORCES[0]
            members = [
                f"P{player + 1}"
                for player in range(8)
                if self.owner[player] and self.force[player] == force
            ]
            return f"force {force + 1} ({', '.join(members)})"
        return PLAYER_GROUPS.get(group, f"group {group}")

    def at(self, number):
        """A place of the map in words: its name, middle and size."""
        if number == 64 or number not in self.places:
            return "anywhere"
        name, (left, top, right, bottom) = self.places[number]
        middle = f"{(left + right) // 2},{(top + bottom) // 2}"
        return f"'{name}' ({middle}; {right - left}x{bottom - top})"

    def read_trigger(self, row):
        runs_for = [f"P{player + 1}" for player in range(8) if row[RUNS_FOR + player]]
        runs_for += [self.who(group) for group in range(12, 27) if row[RUNS_FOR + group]]
        ours = any(
            row[RUNS_FOR + group]
            for group in (self.me, ALL_PLAYERS, FORCES[0] + self.force[self.me])
        )

        steps = []  # (seconds since the start, what happens)
        waited = 0
        repeats = False
        for action in mapdata.actions(row):
            if action.type == WAIT:
                waited += action.time
            elif action.type == PRESERVE:
                repeats = True
            elif text := self.action_text(action):
                steps.append((waited / 1000, text))
        conditions = [self.condition_text(each) for each in mapdata.conditions(row)]
        return Trigger(runs_for, conditions, steps, repeats, ours)

    def condition_text(self, condition):
        who = self.who(condition.group)
        amount = f"{COMPARISONS.get(condition.compare, condition.compare)} {condition.number}"
        units = f"{amount} {UNIT.get(condition.unit, condition.unit)}"
        if condition.compare == AT_LEAST:
            elapsed = f"{clock(condition.number)} elapsed"
        else:
            elapsed = f"elapsed {amount} s"
        state = "set" if condition.compare == SET else "clear"
        texts = {
            1: f"countdown {amount}",
            2: f"{who} has {units}",
            3: f"{who} has {units} at {self.at(condition.place)}",
            4: f"{who} holds {amount} resources",
            5: f"{who} killed {units}",
            11: f"switch {condition.detail + 1} is {state}",
            12: elapsed,
            14: f"opponents {amount}",
            15: f"{who} lost {units}",
            22: "always",
            23: "never",
        }
        return texts.get(condition.type, f"condition {condition.type}")

    def action_text(self, action):
        """What an action does, in words, or None for one that is of no interest here."""
        number, target = action.number, action.target
        what = f"{UNIT.get(action.unit, action.unit)} of {self.who(action.group)}"
        where = self.at(action.place)
        count = number or "all"

        if action.type in CREATE:
            unit = UNIT.get(action.unit, action.unit)
            return f"create {number or 1} {unit} for {self.who(action.group)} at {where}"
        if action.type in (RUN_AI_SCRIPT, RUN_AI_SCRIPT_AT):
            code = struct.pack("<I", target).decode("latin1")
            place = f" at {where}" if action.type == RUN_AI_SCRIPT_AT else ""
            return f"AI script {code} {AI_SCRIPTS.get(code, '')}{place}"

        switching = {4: "set", 5: "clear", 6: "toggle", 11: "randomise"}.get(number, number)
        paying = {7: "gets", 9: "loses"}.get(number, "gets +")
        resource = ("minerals", "gas", "minerals and gas")[min(action.unit, 2)]
        moved_place = self.places.get(target, ("?",))[0]
        door = {5: "close", 6: "toggle"}.get(number, "open")
        relation = {0: "enemy", 1: "ally", 2: "allied victor"}.get(action.unit, action.unit)
        counting = {8: "add to", 9: "subtract from"}.get(number, "set")
        # Other actions use the number of their text differently, so it is looked up only for these
        words = self.text(action.text) if action.type in (TEXT, OBJECTIVES) else ""
        texts = {
            VICTORY: "VICTORY",
            DEFEAT: "DEFEAT",
            TEXT: f"text: {words}",
            OBJECTIVES: f"objectives: {words}",
            13: f"{switching} switch {target + 1}",
            14: f"{counting} countdown {action.time} s",
            22: f"kill all {what}",
            23: f"kill {count} {what} at {where}",
            24: f"remove all {what}",
            25: f"remove {count} {what} at {where}",
            26: f"{self.who(action.group)} {paying} {target} {resource}",
            38: f"move place '{moved_place}' onto {what} within {where}",
            39: f"teleport {count} {what} from {where} to {self.at(target)}",
            42: f"{door} {UNIT.get(action.unit, action.unit)} at {where}",
            43: f"invincible {number}: {what} at {where}",
            46: f"order {what} at {where} to {self.at(target)}",
            48: f"give {count} {what} at {where} to {self.who(target)}",
            49: f"set health of {what} to {target}%",
            57: f"{self.who(action.group)} becomes {relation}",
        }
        return texts.get(action.type)


def newest_walk_map(mission):
    """From the newest game of this mission, or of a fixture made from it."""
    for run in sorted(glob.glob(f"{ROOT}/out/*/"), key=os.path.getmtime, reverse=True):
        try:
            played = read_json(f"{run}read/campaign.json")["mission"]
            if played.split("-")[0] != mission.split("-")[0]:
                continue
            found = mapdata.walk_map(run)
        except (OSError, ValueError, KeyError):
            continue
        if found:
            return found
    return None


# ---- wording ----


def clock(seconds):
    return f"{seconds // 60}:{seconds % 60:02d}"


def tally(units):
    """Such as "3 Zergling, 1 Hydralisk"."""
    counts = Counter(unit.kind for unit in units).most_common()
    return ", ".join(f"{count} {UNIT[kind]}" for kind, count in counts)


def spots(units):
    """Such as "Sunken Colony (10,20) (12,20); Spore Colony (30,20)"."""
    parts = []
    for kind in dict.fromkeys(unit.kind for unit in units):
        where = [f"({unit.x:.0f},{unit.y:.0f})" for unit in units if unit.kind == kind]
        parts.append(f"{UNIT[kind]} {' '.join(where)}")
    return "; ".join(parts)


def troops(units):
    return [unit for unit in units if not is_building(unit.kind)]


def buildings(units):
    return [unit for unit in units if is_building(unit.kind)]


# ---- places and ways ----


def away(unit, x, y):
    return max(abs(unit.x - x), abs(unit.y - y))


def clusters(units, gap=8):
    """The units in groups, each unit within `gap` tiles of another of its group."""
    left = list(units)
    found = []
    while left:
        group = [left.pop(0)]
        for unit in group:  # grows while we go through it
            close = [other for other in left if away(other, unit.x, unit.y) <= gap]
            group += close
            left = [other for other in left if other not in close]
        found.append(group)
    return found


def goal_places(goal):
    if goal["type"] == "rescue":
        return goal["tiles"]
    if goal.get("tiles"):
        return goal["tiles"]
    if "box" in goal:
        left, top, right, bottom = goal["box"]
        return [[(left + right) // 2, (top + bottom) // 2]]
    return []


def in_reach(unit, reach, x, y):
    return (x - unit.x) ** 2 + (y - unit.y) ** 2 <= reach * reach


class Terrain:
    """The tiles one can pass, on foot or by air, and how many guns reach each of them."""

    def __init__(self, mission, guns, by_air):
        self.width, self.height = mission.size
        self.by_air = by_air
        self.open = [
            [by_air or self.has_room(mission.walk, x, y) for x in range(self.width)]
            for y in range(self.height)
        ]
        self.danger = [[0] * self.width for _ in range(self.height)]
        for unit, reach in guns:
            rows = range(max(0, int(unit.y - reach)), min(self.height, int(unit.y + reach) + 1))
            columns = range(max(0, int(unit.x - reach)), min(self.width, int(unit.x + reach) + 1))
            for y in rows:
                for x in columns:
                    self.danger[y][x] += in_reach(unit, reach, x, y)

    @staticmethod
    def has_room(walk, x, y):
        rows = walk[CELLS * y : CELLS * (y + 1)]
        return sum(sum(row[CELLS * x : CELLS * (x + 1)]) for row in rows) >= 12

    def is_open(self, x, y):
        return 0 <= x < self.width and 0 <= y < self.height and self.open[y][x]

    def steps(self, tile):
        """(neighbour, length of the step) for each neighbour one can go to."""
        for dx, dy in NEIGHBOURS:
            x, y = tile[0] + dx, tile[1] + dy
            if not self.is_open(x, y):
                continue
            diagonal = dx and dy
            if diagonal and not (self.is_open(x, tile[1]) and self.is_open(tile[0], y)):
                continue
            yield (x, y), 1.4 if diagonal else 1

    def path(self, start, end, fear):
        """The best way, or None (Dijkstra). A gun in reach costs as much as `fear` more steps."""
        tiles = [(x, y) for x in range(self.width) for y in range(self.height)]
        first = mapdata.nearest([tile for tile in tiles if self.is_open(*tile)], start)
        near_enough = 0 if self.by_air else 3
        best = {first: 0}
        came_from = {}
        queue = [(0, first)]
        while queue:
            cost, tile = heapq.heappop(queue)
            if max(abs(tile[0] - end[0]), abs(tile[1] - end[1])) <= near_enough:
                break
            if cost > best[tile]:
                continue
            for neighbour, length in self.steps(tile):
                x, y = neighbour
                total = cost + length + fear * self.danger[y][x]
                if total < best.get(neighbour, 1e9):
                    best[neighbour] = total
                    came_from[neighbour] = tile
                    heapq.heappush(queue, (total, neighbour))
        else:
            return None

        path = [tile]
        while path[-1] in came_from:
            path.append(came_from[path[-1]])
        return path[::-1]


def ways(mission, end, guns, by_air):
    """The shortest and the quietest way from our start, in words."""
    terrain = Terrain(mission, guns, by_air)
    found = []
    for label, fear in (("shortest", 0.001), ("quietest", 8)):
        path = terrain.path(mission.home, end, fear)
        if not path:
            return ["none: no way through on foot (or a door or ramp the walk map does not show)"]
        met = []
        for x, y in path:
            for unit, reach in guns:
                if in_reach(unit, reach, x, y) and not any(unit is other for other in met):
                    met.append(unit)
        hit = sum(terrain.danger[y][x] > 0 for x, y in path)
        passed = path[:: max(1, len(path) // 9)] + [path[-1]]
        by = " ".join(f"({x},{y})" for x, y in passed)
        found.append(
            f"{label}: {len(path)} tiles, {hit} of them in reach of {len(met)} enemies "
            f"({tally(met) or 'none'}); by {by}"
        )
    return found


# ---- what the mission allows ----


class Settings:
    """A section that says what each player may make or knows.

    It holds one or two tables, each with a row for every one of 12 players, then the usual rows,
    and last whether a player has the usual ones.
    """

    def __init__(self, contents, kinds, tables, player):
        self.contents = contents
        self.kinds = kinds
        self.tables = tables
        self.player = player

    def value(self, table, kind):
        own = self.player * self.kinds + kind
        if self.contents[13 * self.tables * self.kinds + own]:
            return self.contents[(12 * self.tables + table) * self.kinds + kind]
        return self.contents[12 * table * self.kinds + own]


def allowances(mission):
    """For each race we play: what is not allowed, and what is known from the start."""
    # Brood War's maps have longer tables, in sections of their own
    brood_war = "PTEx" in mission.sections
    tech_count, upgrade_count = (44, 61) if brood_war else (24, 46)
    units = Settings(mission.sections["PUNI"], 228, 1, mission.me)
    techs = Settings(mission.sections["PTEx" if brood_war else "PTEC"], tech_count, 2, mission.me)
    upgrades = Settings(
        mission.sections["PUPx" if brood_war else "UPGR"], upgrade_count, 2, mission.me
    )
    allowed, known = 0, 1  # the two tables

    races = [missions.race(mission.name)]
    # In mission 10 we also have a Terran base
    if mission.name.startswith("Protoss10"):
        races.append("Terran")
    if not mission.name.startswith("Protoss"):
        friends = [unit for unit in mission.units if mission.is_friend(unit.player)]
        ours = [*mission.ours, *friends]
        races += [WORKERS[unit.kind] for unit in ours if unit.kind in WORKERS]
    for race in dict.fromkeys(races):
        makes = [kind for kind in MAKES[race] if brood_war or kind not in BROOD_WAR_UNITS]
        researches = [kind for kind in TECHS[race] if kind < tech_count and kind in TECH]
        improves = [kind for kind in UPGRADES[race] if kind < upgrade_count and kind in UPGRADE]
        never = [UNIT[kind] for kind in makes if not units.value(allowed, kind)]
        never += [TECH[kind] for kind in researches if not techs.value(allowed, kind)]
        never += [UPGRADE[kind] for kind in improves if not upgrades.value(allowed, kind)]
        begin = [TECH[kind] for kind in researches if techs.value(known, kind)]
        for kind in improves:
            if level := upgrades.value(known, kind):
                begin.append(f"{UPGRADE[kind]} {level}")
        yield (
            f"- {race}: everything is allowed except {', '.join(never) or 'nothing'}"
            f"; known from the start: {', '.join(begin) or 'nothing'}"
        )


# ---- the sections of the summary; each yields its lines ----


def who_and_what(mission):
    yield "\n## Who and what"
    x, y = mission.home
    yield f"- Us, P{mission.me + 1}, from ({x:.0f},{y:.0f}): " + (
        tally(mission.ours) or "nothing placed"
    )
    for player in range(8):
        units = [unit for unit in mission.units if unit.player == player]
        if units and mission.owner[player] == RESCUABLE:
            yield f"- To be rescued, P{player + 1}: {spots(units)}"
    for player in range(8):
        units = [unit for unit in mission.foes if unit.player == player]
        if units:
            yield (
                f"- Enemy P{player + 1}: {tally(troops(units)) or 'no units'}"
                f" | {tally(buildings(units)) or 'no buildings'}"
            )
    yield from allowances(mission)


class Created:
    """Units that one trigger creates for one player at one moment in one area."""

    def __init__(self, seconds, owner, x, y):
        self.seconds = seconds
        self.owner = owner
        self.x = x
        self.y = y
        self.units = Counter()

    def fits(self, seconds, owner, x, y):
        near = max(abs(self.x - x), abs(self.y - y)) <= 16
        return self.seconds == seconds and self.owner == owner and near

    def __str__(self):
        units = ", ".join(f"{count} {unit}" for unit, count in self.units.items())
        return f"**create for {self.owner} near ({self.x},{self.y})**: {units}"


def summarise(trigger):
    """[(seconds, what happens)] without talk, and with created units put together."""
    steps = []
    created = []
    for seconds, text in trigger.actions:
        found = re.match(r"create (\d+) (.*) for (.*) at .*?\((\d+),(\d+);", text)
        if found:
            place = (seconds, found[3], int(found[4]), int(found[5]))
            group = next((each for each in created if each.fits(*place)), None)
            if not group:
                group = Created(*place)
                created.append(group)
                steps.append((seconds, group))
            group.units[found[2]] += int(found[1])
        elif (seconds, text) not in steps and not text.startswith(("text", "objectives")):
            steps.append((seconds, text))
    return steps


def is_door(trigger, steps):
    """Whether this trigger only opens doors for whoever walks up to them."""
    return (
        len(steps) > 1
        and all(
            " has at least 1 men at 'door" in condition or "marines" in condition.lower()
            for condition in trigger.conditions
        )
        and all(isinstance(what, str) and "Door" in what for _, what in steps)
    )


def trigger_list(mission):
    yield "\n## Triggers, in the map's order"
    doors = []
    for trigger in mission.triggers:
        steps = summarise(trigger)
        if not steps or trigger.actions[-1][1] == "DEFEAT":
            continue
        if is_door(trigger, steps):
            doors += re.findall(r"\((\d+,\d+);", steps[0][1])[:1]
            continue
        conditions = " and ".join(trigger.conditions) or "always"
        repeats = " (repeats)" if trigger.repeats else ""
        what = [(f"+{seconds:g}s " if seconds else "") + str(text) for seconds, text in steps]
        yield f"- [{', '.join(trigger.runs_for)}] {conditions}{repeats} -> {'; '.join(what)}"
    if doors:
        places = " ".join(f"({door})" for door in doors)
        yield f"- Doors that open when we walk up to them: {places}"

    lose = [
        " and ".join(trigger.conditions)
        for trigger in mission.triggers
        if trigger.ours and any(text == "DEFEAT" for _, text in trigger.actions)
    ]
    yield "- **We lose** when: " + "; or ".join(lose)


def goal_text(goal):
    text = f"{goal['type']} {UNIT.get(goal.get('unit'), goal.get('unit'))}"
    if goal.get("n"):
        text += f" x{goal['n']}"
    if goal.get("box"):
        text += f" in {goal['box']}"
    if goal.get("tiles"):
        text += f" at {goal['tiles'][:6]}"
    return text


def distinct_goals(plans):
    """The places of all goals, leaving out those within 10 tiles of an earlier one."""
    found = []
    for plan in plans:
        for goal in plan:
            for x, y in goal_places(goal)[:3]:
                if all(max(abs(x - a), abs(y - b)) >= 10 for a, b in found):
                    found.append((x, y))
    return found


def goal_list(mission, plans):
    yield "\n## The goals and what guards them"
    for number, plan in enumerate(plans, 1):
        yield f"- Way {number}: {' AND '.join(goal_text(goal) for goal in plan)}"
    for x, y in distinct_goals(plans):
        near = [unit for unit in mission.foes if away(unit, x, y) <= 12]
        near.sort(key=lambda unit: away(unit, x, y))
        guns = [unit for unit in near if unit.kind in DEFENCE]
        detectors = [unit for unit in near if unit.kind in DETECTORS]
        yield (
            f"- Within 12 tiles of ({x},{y}): units {tally(troops(near)) or 'none'}"
            f" | guns {spots(guns) or 'none'} | detectors {spots(detectors) or 'none'}"
        )


def created_enemies(mission):
    """Units that triggers create against us, except at the victory."""
    found = []
    for trigger in mission.triggers:
        if any(text == "VICTORY" for _, text in trigger.actions):
            continue
        for _, text in trigger.actions:
            made = re.match(r"create (\d+) (.*) for .*?P(\d+)\)? at .*?\((\d+),(\d+);", text)
            if made and mission.is_foe(int(made[3]) - 1):
                kind, player = KINDS[made[2]], int(made[3]) - 1
                found += [Unit(kind, int(made[4]), int(made[5]), player, 0)] * int(made[1])
    return found


def way_list(mission, plans):
    yield "\n## Ways there (against enemies placed or created by triggers; our own reckoning)"
    if mission.walk is None:
        yield "- No run of this mission has logged a WALKMAP, so no walking routes."

    enemies = mission.foes + created_enemies(mission)
    ground = [
        (unit, GROUND[unit.kind] + is_building(unit.kind))
        for unit in enemies
        if unit.kind in GROUND
    ]
    flak = [(unit, AIR_REACH[unit.kind]) for unit in enemies if unit.kind in AIR]
    for x, y in distinct_goals(plans)[:3]:
        if mission.walk:
            for way in ways(mission, (x, y), ground, by_air=False):
                yield f"- On foot to ({x},{y}), {way}"
        for way in ways(mission, (x, y), flak, by_air=True):
            yield f"- By air to ({x},{y}), {way}"


def base_list(mission):
    yield "\n## Enemy bases, guns against air, detectors"
    for hall in mission.foes:
        if hall.kind not in HALLS:
            continue
        near = [unit for unit in mission.foes if away(unit, hall.x, hall.y) <= 9]
        others = [unit for unit in buildings(near) if unit is not hall]
        yield (
            f"- P{hall.player + 1} {UNIT[hall.kind]} ({hall.x:.0f},{hall.y:.0f}): "
            f"{tally(others) or 'nothing else'} | {tally(troops(near)) or 'no units'}"
        )
    guns = [unit for unit in mission.foes if unit.kind in DEFENCE]
    yield f"- All fixed guns: {spots(guns) or 'none'}"

    flying = [unit for unit in mission.foes if unit.kind in DETECTORS and unit.kind not in DEFENCE]
    groups = [
        f"{len(group)}x{UNIT[group[0].kind]} ({group[0].x:.0f},{group[0].y:.0f})"
        for group in clusters(flying, 6)
    ]
    yield f"- Flying detectors: {' '.join(groups) or 'none'}"


def mineral_list(mission):
    yield "\n## Minerals, nearest first"
    patches = [unit for unit in mission.units if unit.kind in MINERALS]
    fields = [field for field in clusters(patches, 7) if len(field) >= 4]
    fields.sort(key=lambda field: away(field[0], *mission.home))
    for field in fields[:6]:
        x = sum(unit.x for unit in field) / len(field)
        y = sum(unit.y for unit in field) / len(field)
        beside = [unit for unit in mission.units if away(unit, x, y) <= 10]
        gas = [unit for unit in beside if unit.kind in GAS]
        halls = [unit for unit in beside if unit.kind in HALLS]
        enemies = [unit for unit in mission.foes if away(unit, x, y) <= 12]
        amount = sum(unit.resource for unit in field)
        yield (
            f"- ({x:.0f},{y:.0f}): {len(field)} patches, {amount} minerals, {len(gas)} gas"
            + (f"; held by P{halls[0].player + 1}" if halls else "; free")
            + (f"; enemies near: {tally(enemies)}" if enemies else "; no enemy near")
        )


def summary(mission):
    """(title, map data) of a mission."""
    known = brief(mission.name)
    objectives = " ".join(known["goals"][0].split()) if known["goals"] else ""
    title = f"# {mission.name}: {re.sub(r'^(PROTOSS|TERRAN|ZERG) [0-9]+: ', '', objectives)}"
    width, height = mission.size
    about = (
        f"\nMade by tools/maps/dossier.py from the map ({width}x{height}); all of this part is "
        "**map**. Places are tiles. Placed units only: what the enemy builds later comes from its "
        "AI script, which the map only names."
    )
    sections = [
        who_and_what(mission),
        trigger_list(mission),
        goal_list(mission, known["plans"]),
        way_list(mission, known["plans"]),
        base_list(mission),
        mineral_list(mission),
    ]
    return title, "\n".join([about, *(line for section in sections for line in section)])


def write(name):
    """Make the summary of one mission anew. Returns the path of the file."""
    path = f"{PRIVATE}/dossiers/{name}.md"
    old = ""
    if os.path.exists(path):
        with open(path) as file:
            old = file.read()
    kept = re.search(rf"^{NOTES}.*?(?=^{DATA}|\Z)", old, re.M | re.S)
    if kept:
        notes = kept[0].rstrip()
    else:
        notes = f"{NOTES} (written by hand, kept by dossier.py)\n\nNot written yet."

    title, data = summary(Mission(name))
    heading = f"{DATA} (made by dossier.py; edits here are lost)"
    with open(f"{path}.new", "w") as file:
        file.write(f"{title}\n\n{notes}\n\n{heading}\n{data}\n")
    os.replace(f"{path}.new", path)
    print(path, f"{len(notes.split())} words of plans, {len(data.split())} of map data")
    return path


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument(
        "missions", nargs="*", metavar="MISSION", help="such as Protoss09; without any, all ten"
    )
    parser.add_argument("-v", action="store_true", help="also print the summary")
    return parser.parse_args()


def main():
    args = arguments()
    os.makedirs(f"{PRIVATE}/dossiers", exist_ok=True)
    for mission in args.missions or [f"Protoss{number:02d}" for number in range(1, 11)]:
        path = write(mission)
        if args.v:
            with open(path) as file:
                print(file.read())


if __name__ == "__main__":
    main()
