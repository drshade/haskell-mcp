# Upstream server conformance

Run the two active HTTP suites from the repository root with GHC, Cabal,
Node.js 24 and npm installed.

```sh
cabal update
./conformance/run.sh
```

The script builds a separate fixture with the local protocol and server
libraries. Each run uses `npm ci` to install the [upstream runner](https://github.com/modelcontextprotocol/conformance)
and its locked dependencies under `conformance/`. Each invocation starts a temporary server on a free loopback
port, allows that origin, runs the CLI and shuts down the server. No npm
dependency is needed to build or test the published packages.

The script prints the report directory under `dist-newstyle/`. Each scenario
writes a `checks.json` with individual verdicts and protocol references.
CI uploads these reports even when a check fails.

## Inspect one scenario without a baseline

After running the script once, run the following from the root. A nonzero
exit is expected for a scenario with outstanding failures.

```sh
server=$(cabal list-bin --project-file=conformance.project exe:conformance-server)
PATH="$PWD/conformance/node_modules/.bin:$PATH" \
  "$server" --spec-version 2026-07-28 --scenario server-stateless \
  --output-dir dist-newstyle/inspect
```

## Reading the baselines

A green run means the observed failures and warnings match the baseline.
Review each change to a dated YAML file. Add only individual check IDs,
with a reason. Remove expectations alongside a fix. Upstream collapses
repeated IDs to one verdict and tolerates absent or skipped checks.
When upgrading the runner, compare scenario counts (31 legacy and 37
modern in 0.2.0) and check IDs with the previous reports. Investigate
missing coverage before updating the baselines.

- **2025-11-25** covers legacy initialization. We omit session IDs,
  session-level logging, resource subscriptions and server-initiated
  requests. The latter scenarios call diagnostic tools the fixture
  cannot implement on that transport.
- **2026-07-28** covers stateless requests. Outstanding failures concern
  mandatory metadata, header error precedence and missing client capabilities.
  Warnings cover missing resource error details and a probe that supplies
  answers without obtaining a request state first. Our server ignores
  unsolicited answers. Preserve that behaviour when investigating the probe.

The fixture explicitly configures origin validation and change notifications.
The results describe that configuration. These suites do not cover the
default origin policy, stdio, our client or every optional extension.
See [ADR 0015](../specs/ADR_0015_upstream_conformance.md).
