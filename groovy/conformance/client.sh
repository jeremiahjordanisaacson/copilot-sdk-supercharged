#!/usr/bin/env bash
# Starts the prebuilt Groovy conformance client (build it first: bash conformance/build.sh).
# The runner executes this with the groovy/ directory as the working directory; nothing is
# compiled here.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
lib="$here/build/install/groovy-conformance/lib"
if [ ! -d "$lib" ]; then
  echo "conformance client not built; run: bash conformance/build.sh" >&2
  exit 1
fi
# Windows java needs a Windows path; it expands the trailing * itself on every platform.
case "$(uname -s)" in MINGW* | MSYS* | CYGWIN*) lib="$(cygpath -w "$lib")" ;; esac
exec java -cp "$lib/*" conformance.ConformanceClient "$@"
