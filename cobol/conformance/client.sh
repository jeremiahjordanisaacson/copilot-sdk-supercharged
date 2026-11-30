#!/usr/bin/env bash
# Starts the prebuilt COBOL conformance client (bash conformance/build.sh builds it).
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
# The SDK starts the CLI in this process's working directory: use the scenario's empty
# work directory so repository instructions stay out of the conversation.
cd "${CONFORMANCE_WORK_DIR:-$here}"
exec "$here/build/conformance-client"
