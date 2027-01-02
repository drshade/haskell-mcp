#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

cabal build --project-file=conformance.project exe:conformance-server
server=$(cabal list-bin --project-file=conformance.project exe:conformance-server)
reports=$(mktemp -d dist-newstyle/conformance.XXXXXXXX)
echo "Conformance reports in $reports"

status=0
for revision in 2025-11-25 2026-07-28; do
  echo "Testing MCP $revision"
  npm exec --yes --ignore-scripts --package=@modelcontextprotocol/conformance@0.2.0 -- \
    "$server" --spec-version "$revision" --suite active \
    --expected-failures "conformance/$revision.yml" \
    --output-dir "$reports/$revision" || status=1
done
exit "$status"
