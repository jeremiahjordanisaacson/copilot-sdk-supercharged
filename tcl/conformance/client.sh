#!/usr/bin/env bash
# Starts the Tcl conformance client (see conformance/README.md). The runner executes this with
# the tcl/ directory as the working directory. Needs tclsh 8.6+ (TCLSH overrides the command).
exec "${TCLSH:-tclsh}" conformance/client.tcl
