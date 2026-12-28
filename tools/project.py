"""What every tool needs: where the repository is, and reading and writing JSON files."""

import json
import os

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))

# The maps and what is made from them. PW_PRIVATE names another folder, such as that of another copy
PRIVATE = os.path.abspath(os.environ.get("PW_PRIVATE") or f"{ROOT}/private")

CONTAINER_PREFIX = "pw-game-"


def container_name(run):
    """The name of the Docker container that plays the game of this run folder."""
    return CONTAINER_PREFIX + os.path.basename(run)


def read_json(path):
    with open(path) as file:
        return json.load(file)


def write_json(path, value, indent=None):
    with open(path, "w") as file:
        json.dump(value, file, indent=indent)


def read_log(path):
    """The text of a log of the bot. Bytes that are no text are replaced."""
    with open(path, errors="replace") as file:
        return file.read()
