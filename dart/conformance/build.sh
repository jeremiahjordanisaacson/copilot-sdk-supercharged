#!/usr/bin/env bash
# Builds the Dart SDK conformance client once (CI runs this before the runner).
# Output: conformance/build/conformance_client (conformance_client.exe on Windows).
set -euo pipefail
cd "$(dirname "$0")/.."

dart pub get
mkdir -p conformance/build
case "$(uname -s)" in
    MINGW* | MSYS* | CYGWIN*) exe=conformance/build/conformance_client.exe ;;
    *) exe=conformance/build/conformance_client ;;
esac
dart compile exe conformance/client.dart -o "$exe"
