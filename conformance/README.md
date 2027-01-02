# Upstream server conformance

Run the two active HTTP suites from the repository root with GHC, Cabal,
Node.js (CI uses 24) and npm installed.

```sh
cabal update
./conformance/run.sh
```

The script builds a separate fixture with the local protocol and server
libraries. npm fetches the pinned [upstream runner](https://github.com/modelcontextprotocol/conformance)
on first use. Each invocation starts a temporary server on a free loopback
port, allows that origin, runs the CLI and shuts down the server. No npm
dependency is needed to build or test the published packages.

The script prints the report directory under `dist-newstyle/`. Each scenario
writes a `checks.json` with individual verdicts and protocol references.
CI uploads these reports even when a check fails.

## Inspect one scenario without a baseline

After building the fixture, run the following from the root. A nonzero
exit is expected for a scenario with outstanding failures.

```sh
server=$(cabal list-bin --project-file=conformance.project exe:conformance-server)
npm exec --yes --ignore-scripts --package=@modelcontextprotocol/conformance@0.2.0 -- \
  "$server" --spec-version 2026-07-28 --scenario server-stateless \
  --output-dir dist-newstyle/inspect
```

## Reading the baselines

A green run means the observed failures and warnings match the baseline.
Review each change to a dated YAML file. Add only individual check IDs,
with a reason. Remove expectations alongside a fix. Upstream collapses
repeated IDs to one verdict and tolerates absent or skipped checks.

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
