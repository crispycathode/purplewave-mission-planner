#!/usr/bin/env python3
"""Find quiet landing places for Shuttles, from the map alone: ground that no anti-air gun reaches.

For each target it prints the quiet places joined to it on foot, with the least damage by air from
--from (with --most: the shortest walk among those with no more damage than that). Without --to it
prints a map: * quiet, . covered, # no ground.

Where one can walk comes from the game's tile set (--tiles or PW_TILESET, a folder with the game's
*.cv5 and *.vf4 files) or from a game of the mission (--run). Places are in tiles.
"""

import argparse
import collections
import heapq
import math
import os
import struct
import sys

import mapdata
from mapdata import CELLS, COMPUTER
from route import place

# What shoots at the air: reach in tiles, damage a second, half width and height in tiles. Spider
# Mines and Tanks do not
AIR = {
    0: (4, 9.6, 0, 0), 3: (5, 22, 0, 0), 8: (5, 21, 0, 0), 12: (6, 20, 0, 0),
    58: (6, 10, 0, 0), 125: (6, 38, 1.5, 1), 124: (7, 32, 1, 1), 38: (4, 16, 0, 0),
    43: (3, 7, 0, 0), 47: (3, 110, 0, 0), 144: (7, 24, 1, 1), 162: (7, 21, 1, 1),
    66: (4, 16, 0, 0), 72: (5, 30, 0, 0), 60: (5, 15, 0, 0), 70: (4, 28, 0, 0),
}  # fmt: skip
TILE_SETS = (
    "badlands", "platform", "install", "ashworld", "jungle", "desert", "ice", "twilight"
)  # fmt: skip
SHUTTLE_SPEED = 4.43  # pixels a frame, without the faster engines
FRAMES_A_SECOND = 24
SIDES = ((1, 0), (-1, 0), (0, 1), (0, -1))


def walkable(chk, width, height, folder):
    """Whether every part of each tile can be walked on, by the game's tile set."""
    era = TILE_SETS[struct.unpack("<H", chk["ERA "][:2])[0] % len(TILE_SETS)]

    def read(extension):
        name = next(name for name in os.listdir(folder) if name.lower() == era + extension)
        with open(os.path.join(folder, name), "rb") as file:
            return file.read()

    groups, flags = read(".cv5"), read(".vf4")

    def is_walkable(x, y):
        tile = struct.unpack_from("<H", chk["MTXM"], 2 * (x + y * width))[0]
        at = 52 * (tile >> 4) + 20 + 2 * (tile & 15)
        mega = struct.unpack_from("<H", groups, at)[0] if at + 2 <= len(groups) else 0
        return all(flag & 1 for flag in struct.unpack_from("<16H", flags, 32 * mega))

    return [[is_walkable(x, y) for x in range(width)] for y in range(height)]


def walkable_in_run(run, width, height):
    """The same, from the walk map that the bot logged."""
    cells = mapdata.walk_map(run)
    if not cells:
        sys.exit(f"{run}/bot.log holds no walk map: the game never began")
    return [
        [
            all(cells[CELLS * y + b][CELLS * x + a] for a in range(CELLS) for b in range(CELLS))
            for x in range(width)
        ]
        for y in range(height)
    ]


def enemy_units(chk, without):
    """(x, y, kind, player) of the computer's units, leaving out those in the boxes `without`."""
    found = []
    for unit in mapdata.split(chk["UNIT"], mapdata.UNIT_SIZE):
        x, y, kind = struct.unpack_from("<3H", unit, 4)
        player = unit[16]
        x, y = x / mapdata.TILE, y / mapdata.TILE
        if player < 8 and chk["OWNR"][player] == COMPUTER:
            if not any(box[0] <= x <= box[2] and box[1] <= y <= box[3] for box in without):
                found.append((x, y, kind, player))
    return found


def damage_map(units, width, height):
    """The damage a second that a Shuttle takes over each tile."""
    damage = [[0.0] * width for _ in range(height)]
    for x, y, kind, _ in units:
        if kind not in AIR:
            continue
        reach, per_second, half_width, half_height = AIR[kind]
        around = int(reach + 4)
        for row in range(max(0, int(y) - around), min(height, int(y) + around + 1)):
            for column in range(max(0, int(x) - around), min(width, int(x) + around + 1)):
                # From edge to edge; a Shuttle is about two tiles wide
                across = max(0, abs(x - column - 0.5) - half_width - 0.6)
                down = max(0, abs(y - row - 0.5) - half_height - 0.5)
                if math.hypot(across, down) <= reach:
                    damage[row][column] += per_second
    return damage


def walk_from(start, ground):
    """The number of steps from `start` to each tile of the same piece of ground."""
    steps = {start: 0}
    queue = [start]
    for tile in queue:
        for dx, dy in SIDES:
            near = (tile[0] + dx, tile[1] + dy)
            if near in ground and near not in steps:
                steps[near] = steps[tile] + 1
                queue.append(near)
    return steps


def pieces_of(ground):
    """For each tile of ground, the number of its piece."""
    piece = {}
    for tile in sorted(ground, key=lambda tile: (tile[1], tile[0])):
        if tile not in piece:
            number = max(piece.values(), default=-1) + 1
            piece.update(dict.fromkeys(walk_from(tile, ground), number))
    return piece


def flight(start, damage, width, height):
    """The least damage by air from `start` to each tile, and the way: (cost, previous tile)."""
    cost, previous = {start: 0.0}, {}
    queue = [(0.0, start)]
    while queue:
        so_far, tile = heapq.heappop(queue)
        if so_far > cost[tile]:
            continue
        for dx in (-1, 0, 1):
            for dy in (-1, 0, 1):
                x, y = tile[0] + dx, tile[1] + dy
                if not ((dx or dy) and 0 <= x < width and 0 <= y < height):
                    continue
                seconds = mapdata.TILE / SHUTTLE_SPEED / FRAMES_A_SECOND
                total = so_far + math.hypot(dx, dy) * (0.05 + damage[y][x] * seconds)
                if total < cost.get((x, y), 1e18):
                    cost[x, y] = total
                    previous[x, y] = tile
                    heapq.heappush(queue, (total, (x, y)))
    return cost, previous


def land_near(target, args, ground, piece, damage, cost, previous):
    """Print the best places to land for a target."""
    # The piece of ground nearest the target, as buildings often stand on ground of their own
    home = mapdata.nearest(piece, target)
    same = [tile for tile in piece if piece[tile] == piece[home]]
    walk = walk_from(home, ground)

    def has_room(x, y):
        return all(piece.get((x + i, y + j)) == piece[x, y] for i in (-1, 0, 1) for j in (-1, 0, 1))

    roomy = [tile for tile in same if has_room(*tile)]
    quiet = [(x, y) for x, y in roomy if damage[y][x] == 0]
    here = args.start and piece.get(args.start) == piece[home]
    print(
        f"\ntarget {target}: ground of {len(same)} tiles, {len(roomy)} with room to land, "
        f"{len(quiet)} of them quiet" + (f"; {args.start} is on it" if here else "")
    )

    def total(tile):
        return cost.get(tile, 0) + damage[tile[1]][tile[0]] * 3

    near = [tile for tile in roomy if args.most is not None and total(tile) <= args.most + 10]
    ranked = sorted(near, key=walk.get) or sorted(
        quiet or roomy, key=lambda tile: (total(tile), walk[tile])
    )
    best = []
    for tile in ranked:
        if all(math.hypot(tile[0] - other[0], tile[1] - other[1]) > 8 for other in best):
            best.append(tile)
        if len(best) == 4:
            break
    for tile in best:
        way = [tile]
        while way[-1] in previous:
            way.append(previous[way[-1]])
        line = (
            f"  land {tile}: {walk[tile]} tiles on foot, "
            f"under {damage[tile[1]][tile[0]]:.0f} damage a second"
        )
        if cost:
            route = [list(step) for step in way[::-1][::6]] + [list(tile)]
            line += f", {cost[tile] - 0.05 * len(way):.0f} damage on the way, route {route}"
        print(line)


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("mission", help="such as XProtoss07")
    parser.add_argument("--to", metavar="X,Y", type=place, nargs="*", default=[])
    parser.add_argument("--from", dest="start", metavar="X,Y", type=place)
    parser.add_argument("--tiles", metavar="DIR", default=os.environ.get("PW_TILESET"))
    parser.add_argument("--run", metavar="RUN_DIR", help="a game of the mission")
    parser.add_argument("--most", metavar="DAMAGE", type=float)
    parser.add_argument(
        "--without",
        metavar="L,T,R,B",
        type=place,
        nargs="*",
        default=[],
        help="boxes whose guns are gone by then",
    )
    args = parser.parse_args()
    if not (args.run or args.tiles):
        parser.error("give --tiles (or set PW_TILESET), or --run")
    return args


def main():
    args = arguments()
    chk = mapdata.sections(mapdata.scenario(args.mission))
    width, height = struct.unpack("<2H", chk["DIM "][:4])
    if args.run:
        by_tile = walkable_in_run(args.run, width, height)
    else:
        by_tile = walkable(chk, width, height, args.tiles)
    ground = {(x, y) for y in range(height) for x in range(width) if by_tile[y][x]}

    units = enemy_units(chk, args.without)
    by_player = dict(collections.Counter(player for *_, player in units))
    armed = sum(kind in AIR for _, _, kind, _ in units)
    print("computer players:", by_player, " with guns at the air:", armed)

    damage = damage_map(units, width, height)
    if not args.to:
        for y in range(height):
            row = (
                "#" if (x, y) not in ground else "*" if damage[y][x] == 0 else "."
                for x in range(width)
            )
            print(f"{y:3} " + "".join(row))
    cost, previous = {}, {}
    if args.start:
        cost, previous = flight(args.start, damage, width, height)
    piece = pieces_of(ground)
    for target in args.to:
        land_near(target, args, ground, piece, damage, cost, previous)


if __name__ == "__main__":
    main()
