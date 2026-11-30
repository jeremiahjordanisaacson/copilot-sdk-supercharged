#!/usr/bin/env bash
# Runs the protocol conformance suite with the core Python SDK reference client.
#
#   bash test/conformance/reference/run-reference.sh [runner options]    (default: --scenario all)
#
# Installs nothing. Assumptions:
#   - node (^20.19 or >=22.12) is on PATH and test/harness has its dependencies
#     (cd test/harness && npm install --ignore-scripts).
#   - COPILOT_CLI_PATH points at the Copilot CLI to test, or the runner options include --cli <path>.
#   - Some Python (>= 3.9) can `import copilot` with the core SDK's dependencies, for example after
#     `cd python && uv pip install -e ".[dev]"`. Set PYTHON to pick the interpreter; otherwise
#     python3, then python, are tried as installed and then with this repo's python/ on PYTHONPATH.
#   - REFERENCE_NEGATIVE=no-tool-handler|no-tool runs a negative control instead (expected to FAIL).
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../../.." && pwd)"

if [[ -n "${PYTHON:-}" ]]; then candidates=("$PYTHON"); else candidates=(python3 python); fi

python_bin=""
for candidate in "${candidates[@]}"; do
  if command -v "$candidate" >/dev/null 2>&1 && "$candidate" -c 'import copilot' >/dev/null 2>&1; then
    python_bin="$candidate"
    break
  fi
done

if [[ -z "$python_bin" ]]; then
  source_dir="$repo/python"
  separator=":"
  if [[ "${OSTYPE:-}" == msys* || "${OSTYPE:-}" == cygwin* ]]; then
    separator=";"
    command -v cygpath >/dev/null 2>&1 && source_dir="$(cygpath -w "$source_dir")"
  fi
  pythonpath="$source_dir${PYTHONPATH:+$separator$PYTHONPATH}"
  for candidate in "${candidates[@]}"; do
    if command -v "$candidate" >/dev/null 2>&1 && env PYTHONPATH="$pythonpath" "$candidate" -c 'import copilot' >/dev/null 2>&1; then
      python_bin="$candidate"
      export PYTHONPATH="$pythonpath"
      break
    fi
  done
fi

if [[ -z "$python_bin" ]]; then
  echo "error: no Python can import the core Copilot SDK (tried: ${candidates[*]})." >&2
  echo "Install it first (cd python && uv pip install -e \".[dev]\") or set PYTHON to an interpreter that has it." >&2
  exit 2
fi

args=("$@")
if [[ ${#args[@]} -eq 0 ]]; then args=(--scenario all); fi
client=("$python_bin" "$here/python_client.py")
if [[ -n "${REFERENCE_NEGATIVE:-}" ]]; then client+=(--negative "$REFERENCE_NEGATIVE"); fi

# Keep the checkout clean: no __pycache__ next to the reference client or in python/.
export PYTHONDONTWRITEBYTECODE=1
exec node "$here/../run.mjs" "${args[@]}" -- "${client[@]}"
