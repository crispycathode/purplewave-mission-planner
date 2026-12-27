"""What every tool needs: where the repository is, and reading and writing JSON files."""

import json
import os

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def read_json(path):
    with open(path) as file:
        return json.load(file)


def write_json(path, value, indent=None):
    with open(path, "w") as file:
        json.dump(value, file, indent=indent)


def read_log(path):
    """A log of the bot. Its odd bytes, if any, do not matter."""
    with open(path, errors="replace") as file:
        return file.read()
