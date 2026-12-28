#!/usr/bin/env python3
"""Find a way for someone cloaked: past the enemy's detectors and guns as the map places them, and
never through a building.

Being seen where nothing shoots costs little, and being seen in reach of a gun costs most. Places
are in tiles. The last line it prints is the way as a plan file wants it for "route".
"""

import argparse
import json
import struct
import sys

import mapdata
from mapdata import CELLS, MINERALS, is_building
from route import enemies, find_path, place, wide_cells

WAYPOINT_EVERY = 14  # cells

# Reach of each detector, in tiles
DETECTION = {42: 10, 144: 8, 124: 8, 9: 9, 156: 8}
# (reach in tiles, weight) of each gun
GUNS = {
    0: (5, 1), 1: (7, 1), 3: (6, 1.2), 5: (12, 4), 30: (12, 4), 32: (2, 2), 125: (7, 4),
    37: (2, 0.6), 38: (6, 1), 39: (2, 3), 146: (8, 3), 162: (8, 2),
}  # fmt: skip
# Width and height in tiles of buildings and geysers; 3 by 2 where not listed
SIZES = {
    134: (2, 2), 146: (2, 2), 144: (2, 2), 143: (2, 2), 156: (2, 2), 162: (2, 2), 124: (2, 2),
    109: (3, 2), 131: (4, 3), 132: (4, 3), 133: (4, 3), 154: (4, 3), 106: (4, 3), 111: (4, 3),
    113: (4, 3), 114: (4, 3), 188: (4, 2), 160: (4, 3), 167: (4, 3),
}  # fmt: skip
GEYSER = 188


def block_buildings(walkable, mission):
    """Take the cells under the map's buildings, minerals and geysers out of the walk map."""
    chk = mapdata.sections(mapdata.scenario(mission))
    for unit in mapdata.split(chk["UNIT"], mapdata.UNIT_SIZE):
        x, y, kind = struct.unpack_from("<3H", unit, 4)
        if not (is_building(kind) or kind == GEYSER or kind in MINERALS):
            continue
        width, height = SIZES.get(kind, (3, 2))
        x, y = x / mapdata.TILE, y / mapdata.TILE
        for column in range(int((x - width / 2) * CELLS), int((x + width / 2) * CELLS)):
            for row in range(int((y - height / 2) * CELLS), int((y + height / 2) * CELLS)):
                if 0 <= row < len(walkable) and 0 <= column < len(walkable[0]):
                    walkable[row][column] = False


def weights(sources):
    """The sum of the weights of (x, y, reach, weight) over each tile they reach."""
    found = {}
    for x, y, reach, weight in sources:
        for dx in range(-reach - 1, reach + 2):
            for dy in range(-reach - 1, reach + 2):
                if (dx * dx + dy * dy) ** 0.5 <= reach + 0.5:
                    found[x + dx, y + dy] = found.get((x + dx, y + dy), 0) + weight
    return found


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("run", metavar="RUN_DIR", help="a game of that mission, for its walk map")
    parser.add_argument("mission", help="such as XProtoss01")
    parser.add_argument("start", metavar="X,Y", type=place)
    parser.add_argument("goal", metavar="X,Y", type=place)
    return parser.parse_args()


def main():
    args = arguments()
    walkable = mapdata.walk_map(args.run)
    if not walkable:
        sys.exit(f"{args.run}/bot.log holds no walk map: the game never began")
    units = enemies(args.mission)
    block_buildings(walkable, args.mission)
    open_cells = wide_cells(walkable)

    seen = weights(
        (x // CELLS, y // CELLS, DETECTION[kind], 1) for x, y, kind in units if kind in DETECTION
    )
    shot = weights(
        (x // CELLS, y // CELLS, GUNS[kind][0] + 1, GUNS[kind][1])
        for x, y, kind in units
        if kind in GUNS
    )
    danger = {
        tile: 0.6 * shot.get(tile, 0) + (0.3 + 3 * shot.get(tile, 0) if tile in seen else 0)
        for tile in {*seen, *shot}
    }

    free = [(x, y) for y, row in enumerate(open_cells) for x, is_open in enumerate(row) if is_open]
    start, goal = (
        mapdata.nearest(free, (CELLS * tile[0] + 2, CELLS * tile[1] + 2))
        for tile in (args.start, args.goal)
    )
    path = find_path(open_cells, danger, start, goal)
    if not path:
        sys.exit("NO WAY")

    tiles = [(x // CELLS, y // CELLS) for x, y in path]
    exposed = [tile for tile in tiles if tile in seen and tile in shot]
    worst = [(tile, shot[tile]) for tile in dict.fromkeys(exposed)]
    print(
        f"{len(path) / CELLS} tiles; seen and in range {len(exposed) / CELLS} "
        f"weight {sum(shot[tile] for tile in exposed) / CELLS} {worst[::3]}"
    )
    print(json.dumps([list(tile) for tile in tiles[::WAYPOINT_EVERY]] + [list(args.goal)]))


if __name__ == "__main__":
    main()
