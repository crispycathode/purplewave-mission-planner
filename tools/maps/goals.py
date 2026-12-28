"""From a victory trigger back to what the player must do.

A way to win is a list of goals. A condition that a script fulfils (a switch, a unit that a trigger
creates or sends somewhere) is replaced by the conditions of that trigger, to any depth, whoever's
trigger it is. Where several triggers can fulfil it, they make alternative ways.

While reading, a goal's "_after" says how many goals in a chain come before it, and "_trigger"
which trigger asked for it.
"""

import json
from collections import namedtuple

from mapdata import (
    ACCUMULATE,
    ADD_TO,
    ALL_PLAYERS,
    ALWAYS,
    AT_LEAST,
    AT_MOST,
    BRING,
    COMMAND,
    COMPUTER,
    COUNTDOWN,
    CREATE,
    CURRENT_PLAYER,
    CUSTOM_SCORE,
    DEATHS,
    ELAPSED,
    EXACTLY,
    FIRST_BUILDING,
    FOES,
    FORCES,
    GIVE,
    HUMAN,
    KILL,
    MOVE_PLACE,
    NEVER,
    NON_ALLIED,
    OPPONENTS,
    ORDER,
    PRESERVE,
    SCORE,
    SET,
    SET_RESOURCES,
    SET_SCORE,
    SET_SWITCH,
    SET_TIMER,
    SET_TO,
    SWITCH,
    SWITCH_ON,
    VICTORY,
    is_building,
)

# A trigger as read here: `runs_for` is the players it runs for, and `current` the player it means
# by "current player". Conditions and actions are mapdata's, with the unit groups named; the place
# of a condition other than "bring" is anywhere
Trigger = namedtuple("Trigger", "number runs_for current conditions actions")

RESOURCES = ("minerals", "gas", "both")
SHORTEST_WAIT = 30  # seconds; a shorter one is no goal of its own

ANYWHERE = 64  # the place that stands for the whole map

# Things that a worker picks up and carries
ITEMS = {128, 129, *range(215, 220)}
# Also count as buildings: the Stasis Cell, the Psi Disrupter and the like
OTHER_BUILDINGS = (130, 190, 200, 201)

# The types of goals that the bot reads in "plans". The others are only in "newPlans"
PLAIN = ("destroy", "bring", "rescue", "unknown")

MOST_WAYS = 64  # kept at any one step
MOST_CALLS = 50000  # to read the triggers of a mission, before remembering every answer


def counts_as_building(kind):
    return is_building(kind) or kind in OTHER_BUILDINGS


def overlap(a, b):
    """Whether two boxes share a tile. False if either is missing."""
    return bool(a and b) and a[0] <= b[2] and b[0] <= a[2] and a[1] <= b[3] and b[1] <= a[3]


def joined(a, b):
    """The goals of both ways, each once."""
    return a + [goal for goal in b if goal not in a]


def unique(items):
    return [item for number, item in enumerate(items) if item not in items[:number]]


def goal_of(trigger, kind, **more):
    return {"type": kind, **more, "_after": 0, "_trigger": trigger.number}


class Reading:
    """The triggers of one mission, read backwards from the victory."""

    def __init__(self, me, owner, force, units, places, triggers):
        """`units` is (player, kind, x, y) of each placed unit, and `places` maps a number to its
        box in tiles.
        """
        self.me = me
        self.owner = owner
        self.force = force
        self.units = units
        self.boxes = places
        self.triggers = triggers
        # Places that move with a unit: a repeating trigger puts them on it again and again
        self.follows = {
            action.target: action.unit
            for trigger in triggers
            for action in trigger.actions
            if action.type == MOVE_PLACE
            and any(other.type == PRESERVE for other in trigger.actions)
        }
        self.known = {}  # the ways of the triggers read so far
        self.loops = 0  # cut so far
        self.calls = 0
        self.rough = False  # whether to remember answers that a cut loop may have shortened

    # ---- players, places and units ----

    def group(self, group, current):
        """The players a trigger means by a group, when `current` is the current player."""
        if group < 12:
            return [group]
        if group == CURRENT_PLAYER:
            return [current]
        if group in (FOES, NON_ALLIED):
            # The computer's players, or if they have nothing, the human slots of another force
            # (ZergTutorial)
            foes = [p for p in range(8) if self.owner[p] == COMPUTER and p != current]
            if self.placed(foes, "any"):
                return foes
            return foes + [p for p in range(8) if self.owner[p] == HUMAN and p != current]
        if group == ALL_PLAYERS:
            return [p for p in range(8) if self.owner[p]]
        if group in FORCES:
            force = group - FORCES[0]
            return [p for p in range(8) if self.owner[p] and self.force[p] == force]
        return []

    def box(self, place):
        return None if place in (0, ANYWHERE) else self.boxes.get(place)

    def placed(self, players, wanted, box=None):
        """The tiles of placed units of a kind, or a group of kinds. `players` None means all."""

        def is_wanted(kind):
            if kind == wanted or wanted == "any":
                return True
            if wanted == "buildings":
                return counts_as_building(kind)
            return wanted == "men" and kind < FIRST_BUILDING and not counts_as_building(kind)

        return [
            [x, y]
            for player, kind, x, y in self.units
            if (players is None or player in players)
            and is_wanted(kind)
            and (box is None or (box[0] <= x <= box[2] and box[1] <= y <= box[3]))
        ]

    def acting(self, test):
        """The triggers with an action that passes `test(action, trigger)`."""
        return [
            trigger
            for trigger in self.triggers
            if any(test(action, trigger) for action in trigger.actions)
        ]

    def creating(self, kind, players):
        """The triggers that create this kind of unit, for these players if any are given."""

        def creates(action, trigger):
            if action.type not in CREATE or action.unit != kind:
                return False
            return players is None or bool(
                set(self.group(action.group, trigger.current)) & set(players)
            )

        return self.acting(creates)

    # ---- the ways ----

    def ways(self, trigger, seen=frozenset()):
        """The ways to make this trigger fire, or None if it cannot.

        Loops are cut, and what was found without cutting one is remembered.
        """
        number = trigger.number
        if number in seen:
            self.loops += 1
            return None
        if number in self.known:
            return self.known[number]
        self.calls += 1
        if self.calls > MOST_CALLS:
            raise TimeoutError

        loops_before = self.loops
        seen = seen | {number}
        found = [[]]
        for condition in trigger.conditions:
            ways = self.meet(condition, trigger, seen)
            if ways is None:
                found = None
                break
            found = unique([joined(a, b) for a in found for b in ways])[:MOST_WAYS]

        for way in found or []:
            self.note_witness(way, number)
        if self.loops == loops_before or self.rough:
            self.known[number] = found
        return found

    def note_witness(self, way, number):
        """Where one trigger asks for a unit in a box and for enemies in it to die, someone of ours
        must stand there while they die.
        """
        mine = [goal for goal in way if goal["_trigger"] == number]
        brought = [goal for goal in mine if goal["type"] == "bring"]
        killed = [goal for goal in mine if goal["type"] == "destroy"]
        if len(brought) != 1 or not killed:
            return
        box = brought[0]["box"]
        for index, goal in enumerate(way):
            inside = all(
                box[0] - 1 <= x <= box[2] + 1 and box[1] - 1 <= y <= box[3] + 1
                for x, y in goal.get("tiles", [])
            )
            if goal in killed and inside:
                way[index] = {**goal, "box": box, "witness": brought[0]["unit"]}

    def any_of(self, triggers, seen):
        """The ways to make any of these triggers fire, or None if none can."""
        found = []
        for trigger in triggers:
            found += [way for way in self.ways(trigger, seen) or [] if way not in found]
        if not found:
            return None
        understood = [
            way for way in found if not any(goal["type"] in ("unknown", "own") for goal in way)
        ]
        return (understood or found)[:MOST_WAYS]

    def then(self, ways, goal):
        """These ways first, then the goal."""
        return [
            joined(way, [{**goal, "_after": 1 + max((g["_after"] for g in way), default=-1)}])
            for way in ways
        ]

    def first_way(self, triggers, seen):
        """One way through all of these triggers, as far as they can be read."""
        found = [[]]
        for trigger in triggers:
            ways = self.ways(trigger, seen)
            if ways:
                found = [joined(way, ways[0]) for way in found]
        return found

    # ---- one condition ----

    def meet(self, condition, trigger, seen):
        """The ways to meet one condition, or None if there is none."""
        kind, number = condition.type, condition.number
        # Whether it asks for few or none, and not for some
        none = condition.compare == AT_MOST or (condition.compare == EXACTLY and number == 0)

        if kind == ALWAYS:
            return [[]]
        if kind == NEVER:
            return None
        if kind == ELAPSED:
            if condition.compare != AT_LEAST or number < SHORTEST_WAIT:
                return [[]]
            return [[goal_of(trigger, "wait", seconds=number)]]
        if kind == SWITCH:
            # "Not set" is how a script waits its turn, or a guard against a defeat
            if condition.compare != SET:
                return [[]]
            return self.any_of(self.sets_switch(condition.detail), seen)
        if kind == COUNTDOWN:
            return self.countdown(trigger, seen) if none else [[]]
        if kind == ACCUMULATE:
            return self.hoard(condition, trigger, seen)
        if kind == SCORE and condition.detail == CUSTOM_SCORE:
            return [[]] if none else self.raise_counter(condition, trigger, seen)

        players = self.group(condition.group, trigger.current)
        if kind == KILL or (kind == DEATHS and players != [self.me]):
            whom = [p for p in range(8) if p != self.me] if kind == KILL else players
            goal = goal_of(
                trigger,
                "kill",
                unit=condition.unit,
                n=number,
                players=whom,
                tiles=self.placed(whom, condition.unit)[:40],
            )
            return [[goal]]
        if kind not in (COMMAND, BRING):
            unknown = {"is": {OPPONENTS: "opponents", DEATHS: "deaths"}.get(kind, kind)}
            return [[goal_of(trigger, "unknown", condition=unknown)]]
        return self.units_there(condition, trigger, seen, players, none)

    def sets_switch(self, switch):
        def sets(action, trigger):
            return (
                action.type == SET_SWITCH and action.target == switch and action.number == SWITCH_ON
            )

        return self.acting(sets)

    def countdown(self, trigger, seen):
        """A countdown at its end: what starts it, then the wait."""
        found = []
        for other in self.triggers:
            for action in other.actions:
                if action.type == SET_TIMER and action.time:
                    wait = goal_of(trigger, "wait", seconds=action.time)
                    found += self.then(self.ways(other, seen) or [], wait)
        return found or None

    def hoard(self, condition, trigger, seen):
        """Saving up, unless a trigger hands us that much."""
        number = condition.number

        def hands_over(action, other):
            return (
                action.type == SET_RESOURCES
                and action.target >= number
                and action.number in (SET_TO, ADD_TO)
                and self.me in self.group(action.group, other.current)
                and other.number != trigger.number
            )

        gifts = self.acting(hands_over)
        what = RESOURCES[min(condition.detail, 2)]
        saving = [[goal_of(trigger, "hoard", what=what, n=number)]]
        return saving + (self.any_of(gifts, seen) or [] if gifts else [])

    def raise_counter(self, condition, trigger, seen):
        """A counter of the map's own: do what raises it."""
        players = self.group(condition.group, trigger.current)
        ours = self.me if players == [self.me] else -1

        def raises(action, other):
            return (
                action.type == SET_SCORE
                and action.group in (condition.group, ours)
                and action.number == ADD_TO
                and other.number not in seen
            )

        return self.first_way(self.acting(raises), seen)

    def units_there(self, condition, trigger, seen, players, none):
        """A condition "command" or "bring": units that must exist, or be in a place, or be gone."""
        wanted, number = condition.unit, condition.number
        mine = players == [self.me]
        box = self.box(condition.place)

        if condition.place in self.follows:
            ways = self.meeting(wanted, self.follows[condition.place], trigger, seen)
            if ways:
                return ways
        if none:
            return self.gone(condition, trigger, seen, players, box)
        if isinstance(wanted, int) and counts_as_building(wanted) and box:
            # Nobody can walk a building there
            return [[goal_of(trigger, "own", unit=wanted, n=number, box=box)]]

        we_have_it = mine and self.placed([self.me], wanted) and wanted not in ("men", "any")
        if box and not we_have_it:  # does a script send it there?
            senders = self.acting(self.sends(condition, players, box))
            ways = self.any_of(senders, seen) if senders else None
            if ways:
                if not mine:
                    return ways
                # Handed to us there: he must be left standing
                handed = goal_of(trigger, "bring", unit=wanted, n=number, box=box, scripted=True)
                return self.then(ways, handed)
        if box:
            return self.bring(condition, trigger, seen, box)

        def gives(action, other):
            return (
                action.type == GIVE
                and action.unit == wanted
                and self.me in self.group(action.target, self.me)
            )

        gifts = self.acting(gives)
        if self.me in players and len(gifts) >= number and not self.placed([self.me], wanted):
            return self.first_way(gifts[:number], seen)
        if self.me in players and isinstance(wanted, int) and counts_as_building(wanted):
            return [[goal_of(trigger, "build", unit=wanted, n=number)]]
        creators = self.creating(wanted, players) if isinstance(wanted, int) else []
        if creators and not self.placed(players, wanted):
            return self.any_of(creators, seen)
        if self.placed(players, wanted):
            return [[]]
        return [[goal_of(trigger, "rescue", unit=wanted, tiles=self.placed(None, wanted))]]

    def meeting(self, wanted, followed, trigger, seen):
        """A place that moves with the unit `followed`: it and the wanted unit must meet.

        None if the wanted unit is not on the map.
        """
        if wanted == followed:
            return [[]]
        spots = self.placed(None, wanted)
        if not spots:
            return None
        x, y = spots[0]
        box = [x - 1, y - 1, x + 1, y + 1]
        goal = goal_of(trigger, "bring", unit=followed, n=1, box=box, meets=wanted)
        creators = self.creating(followed, None)
        if creators:
            return self.then(self.any_of(creators, seen) or [[]], goal)
        return [[goal]]

    def gone(self, condition, trigger, seen, players, box):
        """None of these units may be left, or no more than a few."""
        wanted = condition.unit
        if players == [self.me]:
            if not box:
                return [[]]
            return [[goal_of(trigger, "alone", box=box, unit=wanted, n=condition.number)]]

        foes = [p for p in players if p != self.me]
        computers = [p for p in foes if self.owner[p] == COMPUTER]
        if computers and (
            self.placed(computers, wanted, box) or not self.placed(foes, wanted, box)
        ):
            foes = computers
        goal = goal_of(
            trigger, "destroy", unit=wanted, players=foes, tiles=self.placed(foes, wanted, box)
        )
        if box:
            goal["box"] = box
        if condition.number:
            goal["leave"] = condition.number
        if goal["tiles"]:
            return [[goal]]

        creators = self.creating(wanted, foes)
        if not creators:
            return [[]]  # nobody has one and nobody ever will
        spots = [
            self.box(action.place)
            for other in creators
            for action in other.actions
            if action.type in CREATE and action.unit == wanted
        ]
        goal["tiles"] = [middle(spot) for spot in spots[:1] if spot]
        return self.then(self.any_of(creators, seen) or [], goal) or None

    def sends(self, condition, players, box):
        """A test for actions that put the wanted unit into the box."""
        wanted = condition.unit
        mine = players == [self.me]

        def sends(action, trigger):
            if action.group not in (condition.group, *players) or action.unit != wanted:
                return False
            if action.type in CREATE:
                return overlap(self.box(action.place), box)
            if action.type == ORDER:
                return action.target == condition.place or (
                    not mine and overlap(self.box(action.target), box)
                )
            return False

        return sends

    def bring(self, condition, trigger, seen, box):
        wanted = condition.unit
        kind = "carry" if wanted in ITEMS else "bring"
        goal = goal_of(trigger, kind, unit=wanted, n=condition.number, box=box)
        at = self.placed(None, wanted)
        if wanted in ITEMS and at:
            goal["from"] = at[0]
        creators = self.creating(wanted, None) if isinstance(wanted, int) and not at else []
        if not creators:
            return [[goal]]
        first = next(
            action
            for action in creators[0].actions
            if action.type in CREATE and action.unit == wanted
        )
        made = self.box(first.place)
        if made:
            goal["from"] = middle(made)
        return self.then(self.any_of(creators, seen) or [[]], goal)

    # ---- the ways to win ----

    def plans(self):
        """The ways to win. Where the goals of a way come in turn, each has a "stage"."""
        try:
            found = self.victories()
        except TimeoutError:
            # Too many loops (XTerran02): remember every answer, at the risk of missing a way
            self.known, self.calls, self.rough = {}, 0, True
            found = self.victories()

        clean = []
        for way in found:
            stages = sorted({goal["_after"] for goal in way})
            goals = []
            for goal in way:
                kept = {key: value for key, value in goal.items() if key[0] != "_"}
                if len(stages) > 1:
                    kept["stage"] = stages.index(goal["_after"]) + 1
                goals.append(kept)
            goals = unique(goals)
            if goals not in clean:
                clean.append(goals)

        # None that asks all that another does, and more
        asks = [
            {
                json.dumps({k: v for k, v in goal.items() if k != "stage"}, sort_keys=True)
                for goal in way
            }
            for way in clean
        ]
        return [
            way for index, way in enumerate(clean) if not any(other < asks[index] for other in asks)
        ]

    def victories(self):
        return [
            way
            for trigger in self.triggers
            if self.me in trigger.runs_for
            and any(action.type == VICTORY for action in trigger.actions)
            for way in self.ways(trigger) or []
        ]


def middle(box):
    return [(box[0] + box[2]) // 2, (box[1] + box[3]) // 2]


def plain_goal(goal):
    """The goal as the bot reads it in "plans", or None if it cannot."""
    # Nothing to do, and the bot holds every escort back until it has this unit too
    if goal.get("scripted"):
        return None
    left_out = ("stage", "witness", "meets", "from", "leave")
    goal = {key: value for key, value in goal.items() if key not in left_out}
    if goal["type"] == "kill":
        # A kill is also met by destroying, if enough stand on the map
        if len(goal["tiles"]) < goal["n"]:
            return None
        return {
            "type": "destroy",
            "unit": goal["unit"],
            "players": goal["players"],
            "tiles": goal["tiles"],
        }
    return goal if goal["type"] in PLAIN else None


def lacking(goal):
    """Whether the bot's "plans" leave out something that must be done for this goal."""
    not_read = goal["type"] not in PLAIN or goal["type"] == "unknown"
    return not_read and not goal.get("scripted")


def for_the_bot(ways):
    """(plans, newPlans).

    "plans" holds only goal types the bot reads: the ways it can carry out in full, or else the ways
    that lack least, without the lacking goals. "newPlans" holds every way whole, with "stage" (only
    the lowest unfinished one is open), and is None if that would say no more.
    """
    cut = []
    for way in ways:
        goals = unique([plain for plain in map(plain_goal, way) if plain])
        cut.append((goals, sum(map(lacking, way))))
    least = min((lack for goals, lack in cut if goals), default=None)
    plans = unique([goals for goals, lack in cut if goals and lack == least])
    if not plans and ways:
        plans = [[]]
    more = any(
        goal["type"] not in PLAIN or "stage" in goal or "scripted" in goal
        for way in ways
        for goal in way
    )
    return plans, ways if more else None
