#!/usr/bin/env python3
"""Wrap each mission's scenario.chk in a map file that StarCraft 1.16.1 can open.

The game then plays it as a Use Map Settings map. The mission itself is not changed.
Maps of Brood War, by their version number, become .scx files and the others .scm.
"""

import argparse
import os
import struct

import mapdata
from project import PRIVATE

WORD = 0xFFFFFFFF

# The kinds of hashes in an MPQ archive, the format of .scm files
POSITION, NAME_A, NAME_B, FILE_KEY = range(4)

# Sections of the newer format, with the number of entries and the size of each
NEW_SECTIONS = (("UNIS", 228, 4048), ("UPGS", 46, 598), ("TECS", 24, 216))


def crypt_table():
    table = [0] * 0x500
    seed = 0x100001
    for index in range(256):
        for kind in range(5):
            seed = (seed * 125 + 3) % 0x2AAAAB
            high = (seed & 0xFFFF) << 16
            seed = (seed * 125 + 3) % 0x2AAAAB
            table[index + kind * 256] = high | (seed & 0xFFFF)
    return table


CRYPT = crypt_table()


def name_hash(name, kind):
    result, seed = 0x7FED7FED, 0xEEEEEEEE
    for char in name.upper().encode("latin-1"):
        result = (CRYPT[kind * 256 + char] ^ (result + seed)) & WORD
        seed = (char + result + seed + (seed << 5) + 3) & WORD
    return result


def encrypt(data, key):
    encrypted = bytearray()
    seed = 0xEEEEEEEE
    for (word,) in struct.iter_unpack("<I", data):
        seed = (seed + CRYPT[0x400 + (key & 0xFF)]) & WORD
        encrypted += struct.pack("<I", word ^ ((key + seed) & WORD))
        key = (((~key << 21) + 0x11111111) & WORD) | (key >> 11)
        seed = (word + seed + (seed << 5) + 3) & WORD
    return bytes(encrypted)


def mpq(name, data, slots=16):
    """An MPQ archive that holds one file, uncompressed."""
    rows = [(WORD, WORD, 0xFFFF, 0xFFFF, WORD)] * slots
    rows[name_hash(name, POSITION) % slots] = (
        name_hash(name, NAME_A),
        name_hash(name, NAME_B),
        0,
        0,
        0,
    )
    hash_table = b"".join(struct.pack("<IIHHI", *row) for row in rows)
    block_table = struct.pack("<4I", 32, len(data), len(data), 0x80000000)

    hashes_at = 32 + len(data)
    blocks_at = hashes_at + len(hash_table)
    size = blocks_at + len(block_table)
    header = struct.pack("<4sIIHHIIII", b"MPQ\x1a", 32, size, 0, 3, hashes_at, blocks_at, slots, 1)
    return (
        header
        + data
        + encrypt(hash_table, name_hash("(hash table)", FILE_KEY))
        + encrypt(block_table, name_hash("(block table)", FILE_KEY))
    )


def extension(chk):
    """.scx from the version of Brood War's maps on."""
    version = dict(mapdata.section_list(chk)).get("VER ", b"\0\0")
    return "scx" if struct.unpack_from("<H", version)[0] >= 205 else "scm"


def map_file(chk):
    """The contents of the map file for this scenario.chk."""
    return mpq("staredit\\scenario.chk", chk)


def readable(chk):
    """The same mission in a format that version 1.16.1 opens: 59, 63 or 205.

    A file of the older format 57 (the Protoss tutorial) has the same sections in the same layout,
    but lacks the three that say whether units, upgrades and techs have settings of their own. Here
    it gets the number 59 and those three sections, each saying "use the game's own values" for
    every entry and zero elsewhere. Nothing that was in the file is changed: terrain, units,
    triggers, places, players and texts stay byte for byte.
    """
    found = mapdata.section_list(chk)
    if dict(found).get("VER ") != struct.pack("<H", 57):
        return chk

    names = {name for name, _ in found}
    newer = [
        (name, struct.pack("<H", 59) if name == "VER " else contents) for name, contents in found
    ]
    for name, entries, size in NEW_SECTIONS:
        if name not in names:
            newer.append((name, b"\x01" * entries + bytes(size - entries)))
    return mapdata.join_sections(newer)


def arguments():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument(
        "chk_dir",
        nargs="?",
        default=f"{PRIVATE}/chk",
        help="a folder with MISSION/staredit/scenario.chk for each mission (private/chk)",
    )
    parser.add_argument(
        "out_dir",
        nargs="?",
        default=f"{PRIVATE}/maps",
        help="where the maps go (private/maps)",
    )
    return parser.parse_args()


def main():
    args = arguments()
    os.makedirs(args.out_dir, exist_ok=True)
    for mission in sorted(os.listdir(args.chk_dir)):
        with open(f"{args.chk_dir}/{mission}/staredit/scenario.chk", "rb") as file:
            chk = file.read()
        path = f"{args.out_dir}/{mission}.{extension(chk)}"
        with open(path, "wb") as file:
            file.write(map_file(readable(chk)))
        print(path)


if __name__ == "__main__":
    main()
