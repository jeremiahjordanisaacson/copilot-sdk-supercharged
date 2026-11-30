#!/usr/bin/env bash
# Checks that the Perl SDK conformance client can run: the SDK's CPAN dependencies
# are installed (with cpanm when missing) and the client compiles.
set -euo pipefail
cd "$(dirname "$0")/.."
if ! perl -Ilib -MGitHub::Copilot::Client -e 1 2>/dev/null; then
    cpanm --notest Moo Type::Tiny File::Which
fi
perl -Ilib -c conformance/client.pl
