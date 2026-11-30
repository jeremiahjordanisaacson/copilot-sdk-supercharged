#!/usr/bin/env bash
# Starts the Perl SDK conformance client (see conformance/README.md). The runner
# sets CONFORMANCE_SCENARIO, CONFORMANCE_WORK_DIR and COPILOT_CLI_PATH.
set -euo pipefail
cd "$(dirname "$0")/.."
exec perl -Ilib conformance/client.pl
