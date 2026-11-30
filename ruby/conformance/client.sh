#!/usr/bin/env bash
# Starts the Ruby conformance client. test/conformance/run.mjs runs this with cwd = ruby/.
# The client needs only the Ruby standard library and the SDK in lib/, so there is no build step.
set -euo pipefail
exec ruby -I lib conformance/client.rb
