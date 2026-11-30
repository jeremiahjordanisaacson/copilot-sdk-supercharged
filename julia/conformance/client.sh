#!/usr/bin/env bash
# Starts the Julia conformance client (see conformance/README.md). The runner executes this
# with the julia/ directory as the working directory; run conformance/build.sh first.
exec julia --project=. --startup-file=no conformance/client.jl
