# mcp-protocol

Shared JSON-RPC envelopes, MCP request and result payloads, and common values.
Use `MCP.Protocol.JsonRpc` for envelopes, `MCP.Protocol.Messages` for methods
and `MCP.Protocol.Types` for definitions and content. No transport is required.

The package covers the messages shared by mcp-server and mcp-client. Server
handlers, interactive input rounds and transport state live in mcp-server.
List messages carry optional opaque cursors. Incoming schemas use `SchemaRaw`
to retain keywords outside the convenience constructors. Compare their JSON
representation when testing a schema round trip.

The codecs preserve the fields modelled here. Optional tool, argument and
prompt descriptions default to empty text. An empty resource MIME type
represents an omitted field. Server titles, experimental capabilities and
other unmodelled metadata can be lost when re-encoding. Unknown content
blocks are retained as `ContentUnknown`, including vendor-specific fields.
