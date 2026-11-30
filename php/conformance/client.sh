#!/usr/bin/env bash
# Starts the PHP conformance client. test/conformance/run.mjs runs this with cwd = php/.
# The SDK has no runtime dependencies, so there is no build step: the client uses Composer's
# autoloader when vendor/ exists and loads the sources from src/ otherwise.
# Set PHP to use a specific interpreter (default: php on PATH).
set -euo pipefail
# PHP notices go to stderr so the CONFORMANCE_RESULT line is the only protocol output on stdout.
exec "${PHP:-php}" -d display_errors=stderr conformance/client.php
