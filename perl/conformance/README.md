# Perl SDK conformance client

`client.pl` runs the protocol conformance scenarios of
[`test/conformance/README.md`](../../test/conformance/README.md) (custom tool,
permission reject, tool progress, ask-user) against the real Copilot CLI, using
only the Perl SDK's public API. It doubles as a usage example for tools,
permission and user input handlers and `report_progress`.

## Run it

From the `perl/` directory, with the SDK's dependencies installed
(`cpanm --installdeps .` or `cpanm Moo Type::Tiny File::Which`) and the replay
proxy's dependencies installed (`cd ../test/harness && npm install --ignore-scripts`):

```bash
export COPILOT_CLI_PATH=/path/to/copilot        # the CLI under test
bash conformance/build.sh                       # checks the dependencies and compiles the client
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows run the same commands from PowerShell; the runner starts
`conformance/client.sh` with Git Bash, whose `perl` needs the SDK's CPAN
dependencies on `PERL5LIB`.

The runner starts the replaying CAPI proxy, sets `CONFORMANCE_SCENARIO`,
`CONFORMANCE_WORK_DIR` and `COPILOT_CLI_PATH`, and judges the single
`CONFORMANCE_RESULT <json>` line the client prints. The client starts the CLI in
`CONFORMANCE_WORK_DIR` (the `cwd` client option), uses it as the session working
directory, and lets the CLI inherit the runner's environment.
