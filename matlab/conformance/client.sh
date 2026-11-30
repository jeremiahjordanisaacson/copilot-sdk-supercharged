#!/usr/bin/env bash
# Starts the MATLAB SDK conformance client under GNU Octave (test/conformance/README.md).
# The runner executes it with the matlab/ directory as the working directory. Set OCTAVE to
# use another octave-cli binary.
set -euo pipefail
exec "${OCTAVE:-octave-cli}" --no-gui --no-window-system --quiet --norc \
  --eval "addpath(pwd); addpath(fullfile(pwd, 'conformance')); conformance_client"
