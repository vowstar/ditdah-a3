#!/usr/bin/env bash
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
set -euo pipefail

if [ "$#" -lt 4 ] || [ "$1" != "--main-class" ] || [ ! -d "$3" ] || [ "$4" != "--" ]; then
  echo "Usage: run_scala.sh --main-class <class> <srcDir> -- [args...]" >&2
  exit 2
fi

mainClass="$2"
srcDir="$3"
shift 4

scalaCli="${DITDAH_SCALA_CLI:-$(command -v scala-cli)}"
javaBin="${DITDAH_JAVA:-$(command -v java)}"
jdkHome="${DITDAH_JDK_HOME:-$(cd "$(dirname "$javaBin")/.." && pwd)}"
jar="${ZAOZI_JAR:?ZAOZI_JAR must be set}"
stdlibJar="${ZAOZI_STDLIB_JAR:-$(dirname "$jar")/stdlib.jar}"
javaLibPath="${CIRCT_INSTALL_PATH:?CIRCT_INSTALL_PATH must be set}/lib:${MLIR_INSTALL_PATH:?MLIR_INSTALL_PATH must be set}/lib"

offlineArgs=()
if [ "${DITDAH_SCALA_OFFLINE:-0}" = "1" ] || [[ "${COURSIER_REPOSITORIES:-}" == file://* ]]; then
  offlineArgs=(--power --offline)
fi

compileArgs=(
  --server=false
  --java-home "$jdkHome"
  --extra-jars "$jar"
  --extra-jars "$stdlibJar"
  --scala-version 3.8.4
  -O=-experimental
)

cacheBase="${DITDAH_SCALA_CACHE:-${XDG_CACHE_HOME:-${HOME:-/tmp}/.cache}/ditdah-a3-scala}"
mkdir -p "$cacheBase"
srcHash=$(
  {
    printf '%s\n' "$scalaCli" "${compileArgs[@]}"
    (cd "$srcDir" && find . -type f -name '*.scala' -print0 | sort -z | xargs -0 sha256sum)
  } | sha256sum | cut -c1-24
)
entryDir="$cacheBase/$srcHash"
lockFile="$cacheBase/$srcHash.lock"

if [ ! -f "$entryDir/ready" ]; then
  (
    flock 9
    if [ ! -f "$entryDir/ready" ]; then
      rm -rf "$entryDir"
      mkdir -p "$entryDir/ws"
      trap 'if [ ! -f "$entryDir/ready" ]; then rm -rf "$entryDir"; fi' EXIT
      "$scalaCli" compile "${offlineArgs[@]}" --print-classpath "${compileArgs[@]}" --workspace "$entryDir/ws" "$srcDir" | tail -n 1 > "$entryDir/cp.txt"
      test -s "$entryDir/cp.txt"
      touch "$entryDir/ready"
    fi
  ) 9>"$lockFile"
fi

cpStr=$(<"$entryDir/cp.txt")
exec "$javaBin" \
  --enable-native-access=ALL-UNNAMED \
  --enable-preview \
  "-Djava.library.path=${javaLibPath}" \
  -cp "$cpStr" \
  "$mainClass" "$@"
