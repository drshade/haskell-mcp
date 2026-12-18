# Releasing

Each package has its own version, changelog and tag. Publishing to Hackage
is irreversible. A push of a matching tag publishes the package and docs
directly. Branch pushes and the old unqualified v* tags do not release.

1. Prepare a reviewed PR with a PVP version and a dated changelog heading
   (`## X.Y.Z.W - YYYY-MM-DD`) under the selected package directory.
   Leave unreleased entries as `???`. Run the root README checks and merge
   after CI passes.
2. Publish mcp-protocol first when the server or client needs an unreleased
   version. Wait for the new version to appear in the Hackage index before
   tagging either dependent. Server and client can then ship independently.
3. On the reviewed main commit choose exactly one package and verify its
   version before tagging. For example, to release the protocol package:

   ```bash
   pkg=mcp-protocol
   version=$(sed -n 's/^version: *//p' "$pkg/$pkg.cabal")
   git tag "$pkg-v$version"
   git push origin "$pkg-v$version"
   ```

4. Monitor the Hackage release workflow. It checks the package-specific tag,
   version and date, runs cabal check, builds and tests the source distribution
   without sibling checkouts, builds Haddock and uploads both artifacts. Verify
   the package page and documentation. If only docs failed, upload only the
   docs for that version.

The repository secret `HACKAGE_AUTH_TOKEN` must belong to a Hackage user
allowed to publish each package. Confirm upload rights for new package names
before the first release. To preview a candidate use `cabal upload` without
`--publish` on a tarball from `cabal sdist "$pkg"`.

## Regenerating CI

After regenerating Haskell-CI, retain the workspace changes that the trigger
patch in cabal.haskell-ci does not cover. Build all three unpacked sdists,
apply strict flags only to local packages, run cabal check in each package
and export MCP_SIMPLE_EXAMPLE from cabal list-bin -v0 before running the tests.
Confirm the integration test prints the example server's startup message.
