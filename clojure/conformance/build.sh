#!/usr/bin/env bash
# Builds the Clojure conformance client once (network allowed): resolves the dependencies,
# AOT-compiles the client and the SDK into conformance/classes, and records the classpath that
# conformance/client.sh starts it with. Needs the Clojure CLI (`clojure`) and a JDK.
set -euo pipefail
cd "$(dirname "$0")/.."

rm -rf conformance/classes
mkdir -p conformance/classes
clojure -M:conformance -e "(binding [*compile-path* \"conformance/classes\"] (compile 'conformance.client))"
clojure -Spath -M:conformance > conformance/classpath.txt
echo "Built the Clojure conformance client (conformance/classes, conformance/classpath.txt)"
