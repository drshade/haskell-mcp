# ADR 0015 — Upstream server conformance testing

- **Status** — Accepted
- **Date** — 2027-01-02
- **Depends on** — —

## Context

The legacy initialize fixtures captured our own encoder's placement of
`instructions` inside `serverInfo`. They could catch changes to that output
but could not tell us it was wrong. We need an independent check of both
the JSON messages and how the server behaves over HTTP.

## Decision

Run the official MCP conformance CLI against a standalone fixture built
with the public server API. Exercise the active server suite once under
2025-11-25 and once under 2026-07-28. Lock the runner and its dependencies in
`conformance/package-lock.json`. Review changes to scenario coverage and
both expected-failure files alongside any upgrade.

Use an isolated Cabal project and one Linux CI job. The fixture supplies
the tools, prompts, resources and change notifications the scenarios need.
It leaves protocol decisions, including error codes and version selection,
to the library. Each run gets its own loopback listener with that origin
explicitly allowed.

## Consequences

The runner checks each revision against its own baseline. A new failure
or a stale expectation fails CI. The same check ID can occur several
times, so inspect the individual reports when working on a known failure.
Keep the golden corpus and Hspec for exact output and transport-specific
tests. The upstream active suite does not establish full compliance.
Client conformance needs an HTTP client adapter and remains separate.

## References

- [Upstream SDK integration guide](https://github.com/modelcontextprotocol/conformance/blob/main/SDK_INTEGRATION.md)
- [Local commands and baseline notes](../conformance/README.md)
- [ADR 0013 on sharing our golden corpus](ADR_0013_conformance_corpus_extraction.md)
