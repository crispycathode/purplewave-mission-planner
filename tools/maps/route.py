#!/usr/bin/env python3
"""Find a way on foot between places of a map, wide enough for a unit and away from enemies.

Places are in tiles, such as 66,118. It looks at cells of 8 pixels, and keeps away from the enemies
the map places. The last line it prints is the way as a plan file wants it for "route".
"""

import argparse
import heapq
import json
import struct
import sys

import mapdata
from mapdata import CELLS

NEIGHBOURS = ((1, 0), (-1, 0), (0, 1), (0, -1), (1, 1), (1, -1), (-1, 1), (-1, -1))
WAYPOINT_EVERY = 24  # cells

SUNKEN_COLONY = 146
HARMLESS = (35, 36, 41, 42)  # larvae, eggs, Drones, Overlords


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("run", metavar="RUN_DIR", help="a game of that mission, for its walk map")
    parser.add_argument("mission", help="such as Protoss09")
    parser.add_argument("places", metavar="X,Y", nargs="+", type=place)
    parser.add_argument("--from", dest="start", metavar="X,Y", type=place, help="the first place")
    return parser.parse_args()


def place(text):
    return tuple(int(number) for number in text.split(","))


def wide_cells(walkable, radius=1):
    """Cells whose neighbours are walkable too. A radius of 1 gives 24 pixels, a Zealot's width."""
    height, width = len(walkable), len(walkable[0])
    around = range(-radius, radius + 1)

    def is_wide(x, y):
        return all(
            0 <= y + dy < height and 0 <= x + dx < width and walkable[y + dy][x + dx]
            for dx in around
            for dy in around
        )

    return [[is_wide(x, y) for x in range(width)] for y in range(height)]


def enemies(mission):
    """(x, y, kind) of the computer's units that the map places, in cells."""
    chk = mapdata.sections(mapdata.scenario(mission))
    owner = chk["OWNR"]
    found = []
    for unit in mapdata.split(chk["UNIT"], mapdata.UNIT_SIZE):
        x, y, kind = struct.unpack_from("<3H", unit, 4)
        player = unit[16]
        if player < 8 and owner[player] == mapdata.COMPUTER:
            found.append((x // 8, y // 8, kind))
    return found


def danger_map(units):
    """How much worse than usual a step on each tile is, for the enemies near it."""
    danger = {}
    for x, y, kind in units:
        if kind in HARMLESS or (kind >= 106 and kind != SUNKEN_COLONY):
            continue
        # Sunken Colonies hit hardest and never leave
        reach, weight = (9, 3) if kind == SUNKEN_COLONY else (7, 0.25)
        for dx in range(-reach, reach + 1):
            for dy in range(-reach, reach + 1):
                distance = (dx * dx + dy * dy) ** 0.5
                if distance <= reach:
                    tile = (x // CELLS + dx, y // CELLS + dy)
                    more = weight * (1 - distance / (reach + 1))
                    danger[tile] = danger.get(tile, 0) + more
    return danger


def find_path(open_cells, danger, start, goal):
    """The cheapest way from cell to cell (Dijkstra), or None."""
    height, width = len(open_cells), len(open_cells[0])
    best = {start: 0}
    came_from = {}
    queue = [(0, start)]
    while queue:
        cost, cell = heapq.heappop(queue)
        if cell == goal:
            break
        if cost > best[cell]:
            continue
        for dx, dy in NEIGHBOURS:
            x, y = cell[0] + dx, cell[1] + dy
            if not (0 <= x < width and 0 <= y < height and open_cells[y][x]):
                continue
            step = 1.414 if dx and dy else 1
            total = cost + step * (1 + danger.get((x // CELLS, y // CELLS), 0))
            if total < best.get((x, y), 1e18):
                best[x, y] = total
                came_from[x, y] = cell
                heapq.heappush(queue, (total, (x, y)))
    if goal not in best:
        return None

    path = [goal]
    while path[-1] != start:
        path.append(came_from[path[-1]])
    return path[::-1]


def nearest_open_cell(open_cells, tile):
    left, top = CELLS * tile[0], CELLS * tile[1]
    near = (
        (x, y)
        for x in range(max(0, left - 16), left + 20)
        for y in range(max(0, top - 16), top + 20)
        if y < len(open_cells) and x < len(open_cells[0]) and open_cells[y][x]
    )
    return mapdata.nearest(near, (left + 2, top + 2))


def main():
    args = arguments()
    walkable = mapdata.walk_map(args.run)
    if not walkable:
        sys.exit(f"{args.run}/bot.log holds no walk map: the game never began")
    open_cells = wide_cells(walkable)
    danger = danger_map(enemies(args.mission))
    tiles = ([args.start] if args.start else []) + args.places

    route = []
    for start, goal in zip(tiles, tiles[1:]):
        path = find_path(
            open_cells,
            danger,
            nearest_open_cell(open_cells, start),
            nearest_open_cell(open_cells, goal),
        )
        if path is None:
            print(start, "->", goal, "NO WAY at this width")
            continue
        print(start, "->", goal, f"{len(path) / CELLS:.0f} tiles")
        route += [[x // CELLS, y // CELLS] for x, y in path[::WAYPOINT_EVERY]]
        route.append(list(goal))
    print(json.dumps(route))


if __name__ == "__main__":
    main()
