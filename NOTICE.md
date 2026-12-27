# What this repository contains from others

| Work | Where | Licence |
|---|---|---|
| [PurpleWave](https://github.com/dgant/PurpleWave) by Dan Gant | `bot/`, with our changes listed in `bot/UPSTREAM.md` | MIT, `bot/license.md` |
| [JBWAPI](https://github.com/JavaBWAPI/JBWAPI) by Jasper Geurtz and others; its client is based on [JavaBWAPIBackend](https://github.com/N00byEdge/JavaBWAPIBackend) by Hannes Bredberg | `bot/3rdparty/jbwapi/`, with our changes listed in `bot/UPSTREAM.md` | MIT, `bot/3rdparty/jbwapi/LICENSE` |
| [BWEM](http://bwem.sourceforge.net/) by Igor Dimitrijevic, in the Java version of the OpenBW team and JavaBWAPI | `bot/3rdparty/jbwapi/src/main/java/bwem/` | MIT/X11, `LICENSE.txt` in that folder |
| [MarineHell](https://github.com/libor-vilimek/marine-hell) by Libor Vilímek, an example bot that comes with JBWAPI | `bot/3rdparty/jbwapi/src/test/java/marinehell/` | MIT, `LICENSE` in that folder |
| [JBWEB](https://github.com/MrTate/JBWEB) by Tate Hawkersmith, after [BWEB](https://github.com/Cmccrave/BWEB) | `bot/3rdparty/jbweb/` | MIT, `bot/3rdparty/jbweb/LICENSE` |
| [JavaJPS](https://github.com/MrTate/JavaJPS), from [jps](https://github.com/kevinsheehan/jps) by Kevin Sheehan | `bot/3rdparty/javajps/` | MIT, at the end of `bot/3rdparty/javajps/README.md` |
| [mjson](https://github.com/bolerio/mjson) by Borislav Iordanov | `bot/3rdparty/mjson/` | Apache 2.0, `bot/3rdparty/mjson/LICENSE.txt` |

Maven downloads the Scala library, Apache Commons Lang and JNA when the bot is built, and puts them into its jar. They are
not in this repository. All three can be used under the Apache Licence 2.0.

The bot talks to the game through [BWAPI](https://github.com/bwapi/bwapi) (LGPL 3.0). It is not included either: you
supply it, as `game/Dockerfile` describes.

StarCraft and its campaign belong to Blizzard Entertainment. Nothing of the game is included here: no program files, maps,
replays, pictures, sound or video. You need your own copy. This project is not connected with Blizzard Entertainment.
