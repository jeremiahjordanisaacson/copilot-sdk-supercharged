#!/usr/bin/env bash
# Builds the Elixir SDK once for the conformance client (CI runs it before the
# runner; it needs network access to fetch the Hex dependencies).
set -euo pipefail
cd "$(dirname "$0")/.."
export MIX_ENV=prod
mix deps.get
mix compile
