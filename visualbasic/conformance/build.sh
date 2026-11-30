#!/usr/bin/env bash
# Builds the Visual Basic SDK and its conformance client once. Run from visualbasic/
# (CI: bash conformance/build.sh).
set -euo pipefail
cd "$(dirname "$0")/.."
dotnet build conformance/Conformance.vbproj -c Release -o conformance/bin --nologo
