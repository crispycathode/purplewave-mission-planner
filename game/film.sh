#!/usr/bin/env bash
# Runs run.sh with a film of the game beside it: /out/film.mp4, one picture for each frame of the game, picture N being
# frame N (film.c; play.py --film). With SOUND=ON also what the game plays, sound.flac, and when each part of it was heard,
# sound.clock. The sound goes with the pictures only as far as the game ran at 24 frames a second.
#
# From the environment, besides what run.sh reads: SOUND, FILM_PRESET and FILM_CRF (settings of libx264).
{ # read whole before it is run, so that an edit does not reach a game that is going

# After the end of a game at --speed 42 the score screen comes late, so run.sh has to wait longer before it stops
sed 's/^sleep 2$/sleep 8/' /opt/run.sh >/tmp/run.sh

if [ "${SOUND:-OFF}" = ON ]; then
  # A sound card that leads nowhere, listened to
  sed -i 's/^sound = OFF/sound = ON/' /tmp/run.sh
  pulseaudio -D --exit-idle-time=-1 --disable-shm=true --log-target=file:/tmp/pulse.log >/dev/null 2>&1
  sleep 1
  pactl load-module module-null-sink sink_name=game rate=44100 >/dev/null
  pactl set-default-sink game
  parec -d game.monitor --format=s16le --rate=44100 --channels=2 --latency-msec=20 2>/dev/null \
    | python3 /opt/listen.py /tmp/sound &
fi

mkfifo /tmp/film
ffmpeg -loglevel error \
  -f rawvideo -pix_fmt pal8 -video_size 640x480 -framerate 24 -i /tmp/film \
  -c:v libx264 -threads 2 -preset "${FILM_PRESET:-veryfast}" -crf "${FILM_CRF:-18}" -pix_fmt yuv420p \
  -movflags frag_keyframe+empty_moov -y /out/film.mp4 </dev/null >/out/film.log 2>&1 &
filmer=$!

bash /tmp/run.sh
wineserver -k

if [ -f /tmp/sound.raw ]; then
  cp /tmp/sound.clock /out/
  ffmpeg -loglevel error -f s16le -ar 44100 -ac 2 -i /tmp/sound.raw -y /out/sound.flac </dev/null
fi
timeout 60 tail --pid=$filmer -f /dev/null
kill -INT $filmer 2>/dev/null
wait $filmer
chown "${OWNER:-0:0}" /out/film.* /out/sound.* 2>/dev/null
exit
}
