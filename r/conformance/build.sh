#!/usr/bin/env bash
# Installs the R SDK from this checkout into conformance/.rlib, the library client.sh loads.
# Needs the package dependencies (jsonlite, R6, processx, uuid) in the default library.
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
sdk="$(cd "$here/.." && pwd)"
rm -rf "$here/.rlib"
mkdir -p "$here/.rlib"
"${R:-R}" CMD INSTALL --no-docs --no-multiarch --no-test-load --library="$here/.rlib" "$sdk"
