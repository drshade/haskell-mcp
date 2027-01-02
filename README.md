# Haskell MCP

Build a Model Context Protocol server, connect to one, or use the wire types
directly. The three packages are versioned and released independently.

| Package | What to import | Use it for |
| --- | --- | --- |
| [mcp-server](mcp-server/README.md) | `MCP.Server`, `MCP.Server.Derive` | Define tools, prompts and resources. Serve them over stdio or Streamable HTTP. |
| [mcp-client](mcp-client/README.md) | `MCP.Client` | Start a stdio server, discover its tools and call them from Haskell. |
| [mcp-protocol](mcp-protocol/README.md) | `MCP.Protocol.Messages`, `MCP.Protocol.Types`, `MCP.Protocol.JsonRpc` | Encode and decode MCP messages without a transport. |

The server and client both depend on the protocol package. Only the server
includes Template Haskell derivation and HTTP serving. For the changes in
server 0.4 see the [upgrade notes](mcp-server/CHANGELOG.md).

## Try it locally

With GHC and Cabal installed, run these commands from the repository root.

```sh
cabal build all
MCP_SIMPLE_EXAMPLE="$(cabal list-bin -v0 exe:simple-example)" cabal test all
```

The environment variable enables a round trip through the [key-value
server](mcp-server/examples/Simple). The client launches it, lists its tools,
stores a value and reads it back. Without the variable each package can also
be tested independently.

See [the release procedure](RELEASING.md) for per-package tags and Hackage uploads.

Run [upstream server conformance checks](conformance/README.md) with
`./conformance/run.sh`. This separate test uses Node.js and npm.
