#!/usr/bin/env bash
# Starts the prebuilt Kotlin conformance client (build it first: bash conformance/build.sh).
# The runner executes this with the kotlin/ directory as the working directory.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
launcher="$here/build/install/kotlin-conformance/bin/kotlin-conformance"
if [ ! -f "$launcher" ]; then
  echo "conformance client not built; run: bash conformance/build.sh" >&2
  exit 1
fi
exec "$launcher" "$@"
