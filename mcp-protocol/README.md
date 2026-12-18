# mcp-protocol

Shared JSON-RPC envelopes, MCP request and result payloads, and common values.
Use `MCP.Protocol.JsonRpc` for envelopes, `MCP.Protocol.Messages` for methods
and `MCP.Protocol.Types` for definitions and content. No transport is required.

The package covers the messages shared by mcp-server and mcp-client. Server
handlers, interactive input rounds and transport state live in mcp-server.
List messages carry optional opaque cursors. Incoming schemas use `SchemaRaw`
to retain keywords outside the convenience constructors. Compare their JSON
representation when testing a schema round trip.
