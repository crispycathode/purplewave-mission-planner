#!/usr/bin/env bash
# One mission: a virtual screen, StarCraft with BWAPI, the bot, and a video of the screen. tools/play.py starts this in
# the image of the Dockerfile beside it.
#
#   /maps      the mission's map            /read      files for the bot, such as campaign.json (optional)
#   /bot.jar   the bot (optional)           /tick.dll  the game's own clock, for repeatable games (optional)
#   /out       where everything lands: the logs, video.mp4, the replay, what the bot wrote, and crash reports
#
# From the environment:
#   MISSION    the map's name without its extension
# and, optional:
#   MAPEXT     the map's extension: scm (default), or scx for Brood War
#   RACE       what the bot plays (default Protoss)
#   SPEED      milliseconds a frame           SEED       of the game's random numbers
#   LIMIT      seconds until the bot is stopped
#   FPS        pictures a second in the video
#   HEAP       megabytes for the bot          JAVA_ARGS  more options for its Java
#   OWNER      uid:gid of the files in /out
set -u
cd /opt/starcraft
cp /maps/*.sc[mx] maps/

cat > bwapi-data/bwapi.ini <<I
[ai]
ai = NULL
ai_dbg = NULL
tournament = NULL
[auto_menu]
auto_menu = SINGLE_PLAYER
pause_dbg = OFF
auto_restart = OFF
map = maps/${MISSION}.${MAPEXT:-scm}
game =
mapiteration = RANDOM
race = ${RACE:-Protoss}
enemy_count = 1
enemy_race = Zerg
game_type = USE_MAP_SETTINGS
game_type_extra =
save_replay = maps/replays/game.rep
[config]
holiday = OFF
[window]
windowed = OFF
[starcraft]
sound = OFF
speed_override = ${SPEED:-42}
seed_override = ${SEED:-1}
drop_players = ON
I

if [ -d /read ]; then
  cp -r /read/. bwapi-data/read/
  cp -r /read/. bwapi-data/AI/
fi

Xvfb :0 -screen 0 640x480x16 -ac >/dev/null 2>&1 &
sleep 1

# No tip of the day and no opening film
for key in "Tip" "IntroX"; do
  wine reg add 'HKCU\Software\Blizzard Entertainment\Starcraft' /v "$key" /t REG_DWORD /d 0 /f >/dev/null 2>&1
done

# For repeatable games tick.dll (see tick.c) is loaded in place of BWAPI.dll, which it loads in turn
library=bwapi-data/BWAPI.dll
if [ -f /tick.dll ]; then
  cp /tick.dll bwapi-data/tick.dll && library=bwapi-data/tick.dll
fi
WINEDEBUG=-all wine bwheadless.exe -e StarCraft.exe -l $library --headful >/out/game.log 2>&1 &

ffmpeg -loglevel error \
  -f x11grab -framerate "${FPS:-12}" -video_size 640x480 -i :0 \
  -c:v libx264 -preset ultrafast -crf 30 -pix_fmt yuv420p \
  -movflags frag_keyframe+empty_moov -y /out/video.mp4 </dev/null >/out/ffmpeg.log 2>&1 &
recorder=$!

if [ -f /bot.jar ]; then
  WINEDEBUG=-all timeout "${LIMIT:-600}" wine /opt/jre/bin/java.exe \
    -Xms${HEAP:-900}m -Xmx${HEAP:-900}m ${JAVA_ARGS:-} -jar 'Z:\bot.jar' >/out/bot.log 2>&1
else
  sleep "${LIMIT:-40}"
fi
echo "bot exit $?" >> /out/bot.log
sleep 2

kill -INT $recorder
wait $recorder
cp -r bwapi-data/write /out/ 2>/dev/null
cp maps/replays/*.rep /out/ 2>/dev/null
cp -r Errors /out/ 2>/dev/null
chown -R "${OWNER:-0:0}" /out
