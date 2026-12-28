#!/usr/bin/env bash
# Build the bot's jar with Maven and JDK 8, in Docker. The first time takes a few minutes for the
# downloads, later ones about a minute. Arguments go to Maven instead of "package". PW_CPUSET and
# PW_CPU_SHARES say where it runs, as for games.
set -eu
root="$(cd "$(dirname "$0")/.." && pwd)"
jar="$root/bot/target/PurpleWave-1.0.jar"
log="$root/build/build.log"
mkdir -p "$root/build/m2"

if ! docker run --rm --cpus 6 --cpu-shares "${PW_CPU_SHARES:-512}" ${PW_CPUSET:+--cpuset-cpus "$PW_CPUSET"} --user "$(id -u):$(id -g)" \
  -e HOME=/tmp/h -e MAVEN_CONFIG=/tmp/h/.m2 \
  -v "$root/build/m2:/m2" -v "$root/bot:/src" -w /src maven:3.9-eclipse-temurin-8 \
  mvn -q -B -Dmaven.repo.local=/m2 -Duser.home=/tmp/h "${@:-package}" >"$log" 2>&1; then
  grep -E 'ERROR|error' "$log" | head -40
  exit 1
fi
ls -la "$jar"
