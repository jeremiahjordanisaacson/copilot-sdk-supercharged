#!/usr/bin/env bash
# Starts the prebuilt Java conformance client (run conformance/build.sh first). The runner
# executes this with cwd = java/ and passes CONFORMANCE_SCENARIO, CONFORMANCE_WORK_DIR and
# COPILOT_CLI_PATH in the environment.
set -euo pipefail
cd "$(dirname "$0")/.."

sep=":"
case "$(uname -s)" in MINGW* | MSYS* | CYGWIN*) sep=";" ;; esac

exec java -cp "conformance/target/classes${sep}target/classes${sep}conformance/target/lib/*" \
    com.github.copilot.conformance.ConformanceClient "$@"
