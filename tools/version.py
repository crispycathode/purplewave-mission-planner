"""What a game depends on, as one short key: the same key means the same test.

play.py records the key of every game, and trials.py reuses the results of games with the same key.
The seed is left out, because one seed does not normally give one game.
"""

import hashlib
import json
import re
import subprocess
import zipfile

from project import ROOT

# How play.py runs a game, apart from what is in campaign.json
BOX = ["--cpus", "3", "--cpu-shares", "256", "--memory", "2500m", "--network", "none"]
CONFIG = {
    "roundrobin": True,
    "logstd": True,
    "multiCPU": True,
    "framemstarget": 12,
    "framemslimit": 30,
}
IMAGE = "pw-campaign:dev"

MISSION_CODE = re.compile(r"Campaign/missions/(Protoss\d\d)")  # code for one mission only


def sha(value):
    """A short hash of some bytes, or of any value that JSON can hold."""
    if not isinstance(value, bytes):
        value = json.dumps(value, sort_keys=True).encode()
    return hashlib.sha256(value).hexdigest()[:12]


def code(jar, mission=None):
    """The hash of a jar's contents, as two builds of the same source differ as files.

    Without a mission it covers the code that all missions share. With one it covers the code that
    only this mission uses, and is None if there is none.
    """
    with zipfile.ZipFile(jar) as archive:
        entries = [entry for entry in archive.infolist() if not entry.is_dir()]
    files = sorted((entry.filename, entry.CRC, entry.file_size) for entry in entries)

    def mission_of(file):
        found = MISSION_CODE.search(file[0])
        return found[1] if found else None

    if mission is None:
        return sha([file for file in files if mission_of(file) is None])
    own = [file for file in files if mission_of(file) == mission.split("-")[0]]
    return sha(own) if own else None


def image_id():
    command = ["docker", "image", "inspect", "-f", "{{.Id}}", IMAGE]
    return subprocess.run(command, capture_output=True, text=True, check=True).stdout.strip()


def parts(settings, jar, seconds, sync=True, config=CONFIG, root=ROOT, repeat=None):
    """Everything a game depends on, each as a hash or a number.

    `settings` is what campaign.json holds: the mission, its brief and plan, the limits, and how the
    game is drawn. `repeat` is for a repeatable game: its seed, the step of the bot's clock, the
    hash of game/tick.c and the step of the game's clock.
    """
    image = image_id()
    with open(f"{root}/private/maps/{settings['mission']}.scm", "rb") as file:
        map_file = file.read()
    with open(f"{root}/game/run.sh") as file:
        start_script = file.read()

    drawing = [settings.get("frameskip"), settings.get("speed")]
    found = {
        "code": code(jar),
        "own_code": code(jar, settings["mission"]),
        "map": sha(map_file),
        "brief": sha(settings["brief"]),
        "plan": sha(settings["plan"]) if settings.get("plan") else None,
        "limits": sha(settings["limits"]) if settings.get("limits") else None,
        "game": sha([start_script, image, BOX, config, *drawing, sync]),
        "seconds": int(seconds),
    }
    if settings.get("branches"):
        found["branches"] = sha(settings["branches"])
    if settings.get("tapeUntil"):
        found["tape"] = settings["tapeUntil"]
    if repeat:
        found["repeat"] = repeat
    return found


def key(version_parts):
    return sha(version_parts)


def family(version_parts):
    """The key without the seed: the version that several seeds are tries of."""
    if not version_parts.get("repeat"):
        return sha(version_parts)
    return sha({**version_parts, "repeat": version_parts["repeat"][1:]})


def pace(log):
    """Frames a second over the game: the middle of it, and the slowest tenth."""
    rates = re.findall(r"CAMPAIGN at \d+ \((\d+) fps", log)
    rates = sorted(int(rate) for rate in rates[1:])  # the first line includes loading
    if not rates:
        return None, None
    return rates[len(rates) // 2], rates[len(rates) // 10]
