#!/usr/bin/env bash
# Builds the F# SDK and its conformance client once. Run from fsharp/ (CI: bash conformance/build.sh).
set -euo pipefail
cd "$(dirname "$0")/.."
dotnet build conformance/Conformance.fsproj -c Release -o conformance/bin --nologo
