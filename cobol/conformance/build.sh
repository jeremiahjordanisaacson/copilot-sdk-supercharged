#!/usr/bin/env bash
# Builds the COBOL SDK conformance client once (GnuCOBOL cobc and a C compiler).
# The runner then starts it through conformance/client.sh.
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p conformance/build
cobc -x -I src -I conformance -o conformance/build/conformance-client \
  conformance/CONFORMANCE-CLIENT.cob conformance/CONFORMANCE-HANDLERS.cob \
  src/COPILOT-CLIENT.cob src/copilot_pipe.c
echo "built conformance/build/conformance-client"
