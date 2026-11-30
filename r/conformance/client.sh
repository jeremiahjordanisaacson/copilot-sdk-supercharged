#!/usr/bin/env bash
# Starts the R conformance client (test/conformance/README.md). The runner executes it with the
# r/ directory as the working directory; run conformance/build.sh once beforehand.
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
exec "${RSCRIPT:-Rscript}" "$here/client.R"
