#!/usr/bin/env bash
# Starts the prebuilt Fortran conformance client (bash conformance/build.sh builds it).
set -euo pipefail
cd "$(dirname "$0")/.."
exec ./conformance/build/conformance_client "$@"
