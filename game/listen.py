"""Write the sound that arrives on standard input (44100 Hz, 16 bits, stereo) to NAME.raw.

Every tenth of a second or so NAME.clock gets a line with how many bytes had arrived by what time of
day, so that sound and game frames can be laid side by side afterwards. film.sh starts this.
"""

import os
import sys
import time

name = sys.argv[1]
received = 0
noted = 0.0
with open(name + ".raw", "wb") as sound, open(name + ".clock", "w") as clock:
    while data := os.read(0, 1 << 16):
        received += len(data)
        sound.write(data)
        now = time.time()
        if now - noted > 0.1:
            clock.write(f"{received} {now:.4f}\n")
            clock.flush()
            sound.flush()
            noted = now
