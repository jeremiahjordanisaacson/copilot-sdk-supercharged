#!/usr/bin/env bash
# Starts the prebuilt Clojure conformance client (run conformance/build.sh first). The runner
# executes this with the SDK directory as the working directory; nothing is compiled here.
set -euo pipefail
cd "$(dirname "$0")/.."

if [ ! -f conformance/classpath.txt ]; then
  echo "conformance/classpath.txt is missing: run bash conformance/build.sh first" >&2
  exit 1
fi
exec java -cp "$(cat conformance/classpath.txt)" clojure.main -m conformance.client
