# StarCraft 1.16.1 with BWAPI 4.4.0, and a 32-bit Windows Java 8 for the bot, under Wine.
#
# The base image is yours to make, because it holds Blizzard's files. It must contain:
#   /opt/starcraft            StarCraft: Brood War 1.16.1, with bwheadless.exe beside StarCraft.exe
#   /opt/starcraft/bwapi-data BWAPI 4.4.0: BWAPI.dll and its data folder
#   wine, Xvfb, ffmpeg, bash  on the path, with a Wine prefix that runs 32-bit programs
# The folder jre/ beside this file must hold a 32-bit Java 8 for Windows (jre/bin/java.exe).
#
#   docker build --build-arg BASE=<your image> -t pw-campaign:dev game/
#
# Never publish the result: it contains the game.
ARG BASE=starcraft-bwapi
FROM ${BASE}
COPY jre/ /opt/jre/
COPY run.sh /opt/run.sh
ENTRYPOINT ["bash", "/opt/run.sh"]
