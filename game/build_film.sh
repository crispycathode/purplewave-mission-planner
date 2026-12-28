#!/usr/bin/env bash
# Build game/film.dll from film.c, in Docker. Only play.py --film needs it.
set -eu
cd "$(dirname "$0")"
docker build -q -t purplewave-tick - > /dev/null <<'DOCKERFILE'
FROM debian:trixie-slim
RUN apt-get update -qq && apt-get install -y -qq --no-install-recommends gcc-mingw-w64-i686-win32
DOCKERFILE
docker run --rm --network none --user "$(id -u):$(id -g)" -v "$PWD:/game" -w /game purplewave-tick \
  i686-w64-mingw32-gcc-win32 -shared -static-libgcc -O2 -s -Wl,--no-insert-timestamp -o film.dll film.c
ls -l "$PWD/film.dll"
