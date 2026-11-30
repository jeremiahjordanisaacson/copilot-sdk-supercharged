#!/usr/bin/env bash
# Builds what the Solidity SDK conformance client runs on, once (CI runs this before the
# runner): the Node.js SDK it wraps (../nodejs), this SDK (dist/) and the client itself
# (conformance/build/client.js).
set -euo pipefail
cd "$(dirname "$0")/.."

if [ ! -d ../nodejs/node_modules ]; then
    (cd ../nodejs && npm install --ignore-scripts)
fi
(cd ../nodejs && npm run build)
# --legacy-peer-deps and no lockfile, like the CI unit test job.
npm install --legacy-peer-deps --no-package-lock
npm run build
npx tsc -p conformance/tsconfig.json
