#!/usr/bin/env python3
"""Turn a moment of a played game into a starting map (a fixture).

With it one part of a mission can be practised without playing the rest: make the fixture, then
play it with play.py NAME. A win on a fixture is practice. Only a win from the mission's real start
counts.

It takes the last snapshot at or before FRAME; the bot logs one every 2400 frames. Kept are our
units with their health, our money, what we had researched, and what had died or been rescued. Not
kept are timers, interceptors, passengers (except heroes we must not lose), what the enemy built or
trained since, and anything still under construction.

A fixture starts from the map the run was played on, so a run on a fixture makes a proper fixture
too. Its triggers run again from the start. Those that had already run no longer pay us or create
units that are ours or dead by now, and their talk is left out: in mission 4 it pauses the game for
92 seconds when Tassadar is found.

Snapshots do not say who was rescued, so that is worked out: buildings by their place, the rest by
what we have and could not have trained, or by a rescued building or hero of the same player close
by.
"""

import argparse
import json
import os
import re
import struct
import sys

import mapdata
from make_maps import map_file
from mapdata import (
    ACTIONS,
    ALWAYS,
    AT_LEAST,
    AT_MOST,
    BRING,
    COMMAND,
    COMPUTER,
    CONDITIONS,
    CREATE,
    DEFEAT,
    ELAPSED,
    FORCES,
    HUMAN,
    MINERALS,
    PRESERVE,
    RESCUABLE,
    ROOT,
    RUNS_FOR,
    SET,
    SET_RESOURCES,
    SET_SWITCH,
    START_LOCATION,
    SWITCH,
    TILE,
    VICTORY,
    Action,
    Condition,
    is_building,
)
from project import read_json, read_log

# Units by the game's own numbers
GEYSER = 188
GAS_BUILDINGS = (110, 149, 157)
HEROES = {
    10, *range(15, 18), *range(19, 24), 25, *range(27, 30), *range(47, 50), *range(51, 58),
    *range(74, 83), 86, 87, 88, 99, 100, 102, 104,
}  # fmt: skip
FLIERS = {
    8, 9, 11, 12, 21, 22, 27, 28, 29, 42, 43, 44, 45, 47, 55, 56, 57, 58, 60, 69, 70, 71, 72, 80,
    82, 84, 86, 88, 98, 100,
}  # fmt: skip
# A building, and what it makes
TRAINS = {
    106: {7},
    111: {0, 1, 32, 34},
    154: {64},
    155: {69, 83, 84},
    160: {61, 65, 66, 67},
    167: {60, 70, 71, 72},
}

# Actions that are talk: waits, pauses, speech, sounds, texts, moving the screen
TALK = (4, 5, 6, 7, 8, 9, 10, 28, 29, 30, 31)
MOST_ACTIONS = 64  # that a trigger can hold
SET_TO = 7  # the action on resources that sets them to an amount
SWITCH_ON = 4

ROOM = 320  # cells one must be able to walk to from a place, or it is a pocket: 20 tiles


# A unit is a row of 36 bytes, as the map holds it


def make_unit(serial, kind, x, y, owner, health=100, shield=100, energy=100):
    row = struct.pack(
        "<IHHHHHHBBBBIHHII",
        serial, x, y, kind, 0, 0, 0x7, owner, health, shield, energy, 0, 0, 0, 0, 0,
    )  # fmt: skip
    return bytearray(row)


def kind_of(unit):
    return struct.unpack_from("<H", unit, 8)[0]


def place_of(unit):
    return struct.unpack_from("<HH", unit, 4)


def owner_of(unit):
    return unit[16]


def gap(unit, x, y):
    """The square of the distance to a place, in pixels."""
    left, top = place_of(unit)
    return (left - x) ** 2 + (top - y) ** 2


def contains(units, unit):
    """Whether this very unit is among them, and not only an equal one."""
    return any(unit is other for other in units)


class Map:
    """A map as fixtures need it: its units and triggers, which may be changed."""

    def __init__(self, name):
        self.raw = mapdata.scenario(name)
        self.sections = mapdata.sections(self.raw)
        self.owner = list(self.sections["OWNR"][:8])
        self.me = self.owner.index(HUMAN)
        self.force = list(self.sections["FORC"][:8])
        self.units = [
            bytearray(row) for row in mapdata.split(self.sections["UNIT"], mapdata.UNIT_SIZE)
        ]
        self.triggers = [
            bytearray(row) for row in mapdata.split(self.sections["TRIG"], mapdata.TRIGGER_SIZE)
        ]

    def controls(self, player, controller):
        return player < 8 and self.owner[player] == controller

    def group(self, group, current):
        """The players a trigger means by a group, when it runs for the player `current`."""
        if group < 8:
            return {group}
        if group == 13:
            return {current}
        if group == 14:
            return {player for player in range(8) if self.owner[player] == COMPUTER}
        if group == 17:
            return {player for player in range(8) if self.owner[player]}
        if group in FORCES:
            return {
                player
                for player in range(8)
                if self.owner[player] and self.force[player] == group - FORCES[0]
            }
        return set()

    def runs_for(self, trigger):
        """The player this trigger runs for: us if we are among them."""
        players = set()
        for group in range(27):
            if group != 13 and trigger[RUNS_FOR + group]:
                players |= self.group(group, -1)
        return self.me if self.me in players else min(players, default=self.me)

    def concerns_us(self, trigger, action):
        return self.me in self.group(action.group, self.runs_for(trigger))

    def box(self, place):
        """The edges of a place, in pixels: left, top, right, bottom."""
        start = (place - 1) * mapdata.PLACE_SIZE
        left, top, right, bottom = struct.unpack_from("<4I", self.sections["MRGN"], start)
        return min(left, right), min(top, bottom), max(left, right), max(top, bottom)

    def created(self, trigger, action):
        """The unit a create action makes, as if it had been placed on the map."""
        left, top, right, bottom = self.box(action.place)
        owner = min(self.group(action.group, self.runs_for(trigger)), default=11)
        return make_unit(0, action.unit, (left + right) // 2, (top + bottom) // 2, owner)


# ---- what had happened by then ----


class History:
    """Our units in all snapshots up to the chosen moment."""

    def __init__(self, played, snapshots):
        self.snapshots = snapshots
        self.placed = [kind_of(unit) for unit in played.units if owner_of(unit) == played.me]
        self.trained = set()  # kinds we may have trained
        for snapshot in snapshots:
            for unit in snapshot["ours"]:
                self.trained |= TRAINS.get(unit[0], set())

    def most(self, kind):
        return max(sum(unit[0] == kind for unit in snapshot["ours"]) for snapshot in self.snapshots)

    def grew(self, kind):
        """How many of this kind joined us that we cannot have made ourselves."""
        if kind in self.trained or is_building(kind):
            return 0
        return max(0, self.most(kind) - self.placed.count(kind))


def is_of_kind(kind, wanted):
    """Whether a unit is what a condition asks for, which may be a group of units."""
    if wanted == 229:  # any unit
        return True
    if wanted == 230:  # men
        return not is_building(kind)
    if wanted == 231:  # buildings
        return is_building(kind)
    return kind == wanted


def is_true(played, trigger, condition, snapshot, switches):
    """Whether a condition held at a snapshot. False if a snapshot cannot tell."""
    if condition.type == ALWAYS:
        return True
    if condition.type == ELAPSED:
        return condition.compare == AT_MOST or condition.number * 24 <= snapshot["frame"]
    if condition.type == SWITCH:
        return (condition.detail in switches) == (condition.compare == SET)
    if condition.type not in (COMMAND, BRING) or condition.compare != AT_LEAST:
        return False
    if played.me not in played.group(condition.group, played.runs_for(trigger)):
        return False

    left, top, right, bottom = 0, 0, 1 << 16, 1 << 16
    if condition.type == BRING:
        left, top, right, bottom = played.box(condition.place)
    there = sum(
        is_of_kind(unit[0], condition.unit)
        and left <= unit[1] <= right
        and top <= unit[2] <= bottom
        for unit in snapshot["ours"]
    )
    return condition.number <= there


def fired(played, snapshots, grew):
    """The numbers of the triggers that had run by the last snapshot, as far as one can tell.

    `grew` says how many of a kind of unit joined us that we did not make. Triggers that end the
    game or repeat are left alone.
    """
    done = []
    switches = set()

    def had_run(trigger):
        actions = mapdata.actions(trigger)
        conditions = mapdata.conditions(trigger)
        if not conditions:
            return False
        if any(action.type in (VICTORY, DEFEAT, PRESERVE) for action in actions):
            return False
        gave_us_units = any(
            action.type in CREATE and played.concerns_us(trigger, action) and grew(action.unit)
            for action in actions
        )
        if gave_us_units and all(
            condition.type in (BRING, SWITCH, ELAPSED) for condition in conditions
        ):
            return True
        return any(
            all(is_true(played, trigger, condition, snapshot, switches) for condition in conditions)
            for snapshot in snapshots
        )

    while True:
        new = [
            number
            for number, trigger in enumerate(played.triggers)
            if number not in done and had_run(trigger)
        ]
        if not new:
            return done
        # What they switched may let others run
        done += new
        for number in new:
            for action in mapdata.actions(played.triggers[number]):
                if action.type == SET_SWITCH:
                    change = switches.add if action.number == SWITCH_ON else switches.discard
                    change(action.target)


def together(units):
    """The units in groups that stand together."""
    left = list(units)
    groups = []
    while left:
        group = [left.pop()]
        for unit in group:  # grows while we go through it
            close = [other for other in left if gap(other, *place_of(unit)) < 160**2]
            group += close
            left = [other for other in left if other not in close]
        groups.append(group)
    return groups


def rescued(friends, history):
    """Which rescuable units, placed or created, had joined us."""
    ours = [unit for snapshot in history.snapshots for unit in snapshot["ours"]]
    found = []
    for friend in friends:
        kind = kind_of(friend)
        if is_building(kind) and any(
            unit[0] == kind and gap(friend, unit[1], unit[2]) < TILE**2 for unit in ours
        ):
            found.append(friend)

    def reach(group):
        return min((gap(friend, unit[1], unit[2]) for friend in group for unit in ours), default=0)

    for kind in {kind_of(friend) for friend in friends if not is_building(kind_of(friend))}:
        joined = history.grew(kind)
        # Units standing together are rescued together
        groups = together(friend for friend in friends if kind_of(friend) == kind)
        while joined > 0 and groups:
            best = min(
                groups,
                key=lambda group: (len(group) < joined, abs(len(group) - joined), reach(group)),
            )
            groups.remove(best)
            found += best
            joined -= len(best)

    sure = [friend for friend in found if is_building(kind_of(friend)) or kind_of(friend) in HEROES]

    def came_along(friend):
        """Whether it stood close to somebody of the same player who joined us."""
        if contains(found, friend) or is_building(kind_of(friend)):
            return False
        return history.most(kind_of(friend)) and any(
            owner_of(other) == owner_of(friend) and gap(friend, *place_of(other)) < (16 * TILE) ** 2
            for other in sure
        )

    return found + [friend for friend in friends if came_along(friend)]


# ---- room to stand ----


def unit_sizes():
    """For each kind of unit the pixels it takes left, up, right and down, from BWAPI's source."""
    path = f"{ROOT}/bot/3rdparty/jbwapi/src/main/java/bwapi/UnitTypeContainer.java"
    with open(path) as file:
        source = file.read()
    rows = re.search(r"unitDimensions = \{(.*?)\n    \};", source, re.S)[1]
    return [
        tuple(int(number) for number in re.findall(r"\d+", row))[2:]
        for row in re.findall(r"\{([^{}]*)\}", rows)
    ]


class Ground:
    """Where units can stand and walk, in cells of 8 pixels."""

    def __init__(self, walk, units):
        self.walk = walk
        self.height, self.width = len(walk), len(walk[0])
        self.sizes = unit_sizes()
        self.built_on = set()
        for kind, x, y, *_ in units:
            if is_building(kind):
                self.built_on.update(self.cells(kind, x, y))

    def cells(self, kind, x, y):
        """The cells a unit covers when it stands at these pixels."""
        left, up, right, down = self.sizes[kind]
        for column in range((x - left) // 8, (x + right) // 8 + 1):
            for row in range((y - up) // 8, (y + down) // 8 + 1):
                yield column, row

    def fits(self, kind, cell):
        x, y = cell
        return all(
            0 <= column < self.width
            and 0 <= row < self.height
            and self.walk[row][column]
            and (column, row) not in self.built_on
            for column, row in self.cells(kind, x * 8 + 4, y * 8 + 4)
        )

    def has_room(self, kind, cell):
        """Whether a unit fits here and can walk on from here."""
        if not self.fits(kind, cell):
            return False
        reached = [cell]
        seen = {cell}
        for x, y in reached:  # grows while we go through it
            if len(reached) >= ROOM:
                break
            for neighbour in ((x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)):
                if neighbour not in seen and self.fits(kind, neighbour):
                    seen.add(neighbour)
                    reached.append(neighbour)
        return len(reached) >= ROOM


def unstick(units, walk):
    """Move walkers that do not fit where they stand, or stand in a pocket, to the nearest room.

    Units are [kind, x, y, ...] and are changed in place. Returns the kinds of those that moved.
    """
    ground = Ground(walk, units)
    moved = []
    for unit in units:
        kind, x, y = unit[:3]
        if is_building(kind) or kind in FLIERS:
            continue
        column, row = x // 8, y // 8
        around = [
            (a, b) for a in range(column - 24, column + 25) for b in range(row - 24, row + 25)
        ]
        around.sort(key=lambda cell: (cell[0] - column) ** 2 + (cell[1] - row) ** 2)
        if any(ground.has_room(kind, cell) for cell in around[:9]):
            continue  # a few pixels off is only rounding
        spot = next((cell for cell in around if ground.has_room(kind, cell)), None)
        if spot:
            unit[1], unit[2] = spot[0] * 8 + 4, spot[1] * 8 + 4
            moved.append(kind)
    return moved


# ---- the new map ----


def with_learnt(contents, kinds, player, learnt):
    """A section PTEC or UPGR in which this player starts with these [(kind, level)].

    Both hold the same five tables, a byte for each of 12 players and all kinds: what can be
    learnt, what is known at the start, the usual values of both (one row each), and whether a
    player has the usual ones.
    """
    changed = bytearray(contents)
    known = 12 * kinds
    usual = 26 * kinds
    for kind, level in learnt:
        own = player * kinds + kind
        changed[own] = max(changed[own], level)
        changed[known + own] = level
        changed[usual + own] = 0
    return bytes(changed)


class Fixture:
    """The map being made, step by step, from the last of these snapshots."""

    def __init__(self, mission, snapshots, learnt):
        self.mission = mission
        self.played = Map(mission)
        self.first = Map(mission.split("-")[0])  # the mission itself, if this was a fixture
        self.me = self.played.me
        self.history = History(self.played, snapshots)
        self.snapshot = {**snapshots[-1], **(learnt or {})}
        self.ours = [list(unit) for unit in self.snapshot["ours"]]
        self.notes = []

        self.done = fired(self.played, snapshots, self.history.grew)
        self.actions = {number: mapdata.actions(self.trigger(number)) for number in self.done}
        # What those triggers had created counts as units on the map. Each keeps its action, so
        # that this can be dropped. The actions are compared by identity, as several can be equal
        self.created = [
            (self.played.created(self.trigger(number), action), action)
            for number in self.done
            for action in self.actions[number]
            if action.type in CREATE
        ]
        units = [unit for unit in self.played.units if kind_of(unit) != START_LOCATION]
        units += [unit for unit, _ in self.created]
        self.others = [unit for unit in units if owner_of(unit) != self.me]
        self.rescued = []

    def trigger(self, number):
        return self.played.triggers[number]

    def take_rescued(self):
        friends = [
            unit
            for unit in self.others
            if self.played.controls(owner_of(unit), RESCUABLE) and kind_of(unit) < MINERALS[0]
        ]
        self.rescued = rescued(friends, self.history)
        self.others = [unit for unit in self.others if not contains(self.rescued, unit)]

    def remove_gone(self):
        """Take away what had died, and the minerals that had been mined out."""

        def could_be(unit, kind, x, y):
            if kind in MINERALS:
                same = kind_of(unit) in MINERALS
            else:
                same = kind_of(unit) == kind and owner_of(unit) < 8
            fixed = is_building(kind) or kind in MINERALS
            return same and (not fixed or gap(unit, x, y) < TILE**2)

        for kind, x, y in self.snapshot["gone"]:
            candidates = [unit for unit in self.others if could_be(unit, kind, x, y)]
            if candidates:
                nearest = min(candidates, key=lambda unit: gap(unit, x, y))
                self.others = [unit for unit in self.others if unit is not nearest]

    def vital_heroes(self):
        """The units whose loss loses the mission."""
        found = set()
        for trigger in self.first.triggers:
            if any(action.type == DEFEAT for action in mapdata.actions(trigger)):
                for condition in mapdata.conditions(trigger):
                    none_left = condition.compare == AT_MOST and condition.number == 0
                    if condition.type == COMMAND and none_left and condition.unit < 228:
                        found.add(condition.unit)
        return found

    def count_in_mission(self, kind):
        """How many of this kind the mission has that are not the enemy's."""
        first = self.first
        count = sum(
            kind_of(unit) == kind and first.owner[owner_of(unit)] != COMPUTER
            for unit in first.units
            if owner_of(unit) < 8
        )
        for trigger in first.triggers:
            for action in mapdata.actions(trigger):
                if action.type in CREATE and action.unit == kind:
                    owners = first.group(action.group, first.runs_for(trigger))
                    count += not any(first.owner[player] == COMPUTER for player in owners)
        return count

    def check_heroes(self):
        """Never more heroes than the mission has, and none missing whom we must not lose."""
        for kind in {unit[0] for unit in self.ours} & HEROES:
            same = [unit for unit in self.ours if unit[0] == kind]
            same.sort(key=lambda unit: -unit[3])  # the healthiest stay
            for unit in same[max(1, self.count_in_mission(kind)) :]:
                self.ours.remove(unit)
                self.notes.append(f"dropped a copy of unit {kind}")

        for kind in self.vital_heroes():
            seen = [
                unit
                for snapshot in reversed(self.history.snapshots)
                for unit in snapshot["ours"]
                if unit[0] == kind
            ]
            if seen and not any(unit[0] == kind for unit in self.ours):
                self.ours.append(list(seen[0]))
                self.notes.append(f"unit {kind} was aboard something: put where it last stood")

    def free_walled_in(self, walk):
        for kind in unstick(self.ours, walk):
            self.notes.append(f"unit {kind} was walled in: moved to the nearest open ground")

    def our_units(self):
        """Our units as rows of the map. Gas buildings take the place of their geysers."""
        gas = (GEYSER, *GAS_BUILDINGS)
        gas_left = {
            place_of(unit): bytes(unit[20:24]) for unit in self.played.units if kind_of(unit) in gas
        }
        rows = []
        for number, (kind, x, y, health, shield, energy) in enumerate(self.ours):
            row = make_unit(1000000 + number, kind, x, y, self.me, health, shield, energy)
            if kind in GAS_BUILDINGS:
                row[20:24] = gas_left.get((x, y), struct.pack("<I", 5000))
                struct.pack_into("<H", row, 14, 0x17)  # so that the game reads the amount
                self.others = [
                    unit
                    for unit in self.others
                    if not (kind_of(unit) in gas and gap(unit, x, y) < 64**2)
                ]
            rows.append(row)
        return rows

    def rewrite_triggers(self):
        """Let the triggers that had run do again only what a new game needs of them."""
        dropped = {id(action) for unit, action in self.created if not contains(self.others, unit)}
        paid = False
        for number in self.done:
            trigger = self.trigger(number)
            runs_for = self.played.runs_for(trigger)
            kept = [
                action
                for action in self.actions[number]
                if id(action) not in dropped
                and action.type not in TALK
                and not (
                    action.type == SET_RESOURCES
                    and self.me in self.played.group(action.group, runs_for)
                )
            ]
            # Our money, in place of what the mission first paid us
            if not paid and runs_for == self.me and len(kept) <= MOST_ACTIONS - 2:
                kept = self.payment() + kept
                paid = True

            conditions = mapdata.conditions(trigger)
            if any(condition.type in (COMMAND, BRING) for condition in conditions):
                # What it waited for has happened
                always = struct.pack("<3IH4B2x", *Condition(0, 0, 0, 0, 0, ALWAYS, 0, 0))
                trigger[CONDITIONS] = always.ljust(320, b"\0")
            packed = b"".join(struct.pack("<6IH3B3x", *action) for action in kept)
            trigger[ACTIONS] = packed.ljust(2048, b"\0")
        if not paid and self.snapshot["minerals"] + self.snapshot["gas"]:
            self.notes.append("no opening trigger of ours to pay our money")

    def payment(self):
        return [
            Action(0, 0, 0, 0, self.me, self.snapshot[name], resource, SET_RESOURCES, SET_TO, 0)
            for resource, name in enumerate(("minerals", "gas"))
        ]

    def scenario(self, our_units):
        """The new scenario.chk. Sections that do not change stay byte for byte."""
        sections = self.played.sections
        created = [unit for unit, _ in self.created]
        starts = [unit for unit in self.played.units if kind_of(unit) == START_LOCATION]
        placed = [unit for unit in self.others if not contains(created, unit)]
        changed = {
            "UNIT": b"".join(starts + placed + our_units),
            "TRIG": b"".join(self.played.triggers),
        }
        techs = [(tech, 1) for tech in self.snapshot.get("techs", []) if tech < 24]
        if techs:
            changed["PTEC"] = with_learnt(sections["PTEC"], 24, self.me, techs)
        upgrades = [each for each in self.snapshot.get("upgrades", []) if each[0] < 46]
        if upgrades:
            changed["UPGR"] = with_learnt(sections["UPGR"], 46, self.me, upgrades)

        return mapdata.join_sections(
            (name, changed.pop(name, contents))
            for name, contents in mapdata.section_list(self.played.raw)
        )


def read_snapshots(run):
    lines = re.findall(r"SNAPSHOT (\{.*\})", read_log(f"{run}/bot.log"))
    return [json.loads(line) for line in lines]


def make(run, frame, learnt=None):
    """The new scenario.chk, and what went into it."""
    run = run.rstrip("/")
    mission = read_json(f"{run}/read/campaign.json")["mission"]
    snapshots = [snapshot for snapshot in read_snapshots(run) if snapshot["frame"] <= frame]

    fixture = Fixture(mission, snapshots, learnt)
    fixture.take_rescued()
    fixture.remove_gone()
    fixture.check_heroes()
    walk = mapdata.walk_map(run)
    if walk:
        fixture.free_walled_in(walk)
    our_units = fixture.our_units()
    fixture.rewrite_triggers()
    chk = fixture.scenario(our_units)

    created = [unit for unit, _ in fixture.created]
    info = {
        "frame": fixture.snapshot["frame"],
        "from": mission,
        "ours": len(our_units),
        "others": sum(not contains(created, unit) for unit in fixture.others),
        "rescued": len(fixture.rescued),
        "triggers run": len(fixture.done),
        "notes": fixture.notes,
    }
    return chk, info


def save(name, chk):
    folder = f"{ROOT}/private/chk/{name}/staredit"
    os.makedirs(folder, exist_ok=True)
    with open(f"{folder}/scenario.chk", "wb") as file:
        file.write(chk)
    with open(f"{ROOT}/private/maps/{name}.scm", "wb") as file:
        file.write(map_file(chk))


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("run", metavar="RUN_DIR", help="the game, such as out/try8")
    parser.add_argument("frame", metavar="FRAME", type=int)
    parser.add_argument(
        "name", metavar="NAME", nargs="?", help="of the new map (default MISSION-FRAME)"
    )
    parser.add_argument("-f", action="store_true", help="overwrite a map of that name")
    parser.add_argument(
        "--learnt",
        metavar="JSON",
        type=json.loads,
        help="what we had researched, by the game's own numbers, if the snapshots do not say it, "
        """such as '{"techs": [19], "upgrades": [[33, 1]]}' for storms and the Dragoons' range""",
    )
    return parser.parse_args()


def main():
    args = arguments()
    chk, info = make(args.run, args.frame, args.learnt)
    name = args.name or f"{info['from'].split('-')[0]}-{args.frame}"
    if os.path.exists(f"{ROOT}/private/maps/{name}.scm") and not args.f:
        sys.exit(f"{name} exists, and a game may be using it: choose another name, or -f")
    save(name, chk)
    print(f"{name}:", ", ".join(f"{key} {value}" for key, value in info.items()))


if __name__ == "__main__":
    main()
