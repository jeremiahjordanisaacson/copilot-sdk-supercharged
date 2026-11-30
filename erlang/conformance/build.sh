#!/usr/bin/env bash
# Builds the Erlang SDK once for the conformance client (CI runs it before the
# runner; it needs network access to fetch jsx).
set -euo pipefail
cd "$(dirname "$0")/.."
rebar3 compile
