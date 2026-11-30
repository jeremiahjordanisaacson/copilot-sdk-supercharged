#!/usr/bin/env bash
# Installs and precompiles the Julia SDK so the conformance client starts without network
# access (the runner's proxy blocks package registries).
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
julia --project=. --startup-file=no -e 'using Pkg; Pkg.instantiate(); Pkg.precompile()'
