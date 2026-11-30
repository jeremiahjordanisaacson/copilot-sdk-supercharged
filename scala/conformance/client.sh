#!/usr/bin/env bash
# Starts the prebuilt Scala conformance client (build it first: bash conformance/build.sh).
# The runner executes this with the scala/ directory as the working directory.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
classpath_file="$here/target/classpath.txt"
if [ ! -f "$classpath_file" ]; then
  echo "conformance client not built; run: bash conformance/build.sh" >&2
  exit 1
fi
java="java"
if [ -n "${JAVA_HOME:-}" ]; then
  java_home="$JAVA_HOME"
  if command -v cygpath >/dev/null 2>&1; then java_home="$(cygpath -u "$java_home")"; fi
  java="$java_home/bin/java"
fi
exec "$java" -cp "$(cat "$classpath_file")" conformance.ConformanceClient "$@"
