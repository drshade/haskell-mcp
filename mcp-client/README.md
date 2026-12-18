# mcp-client

An MCP client for Haskell. Connect to a trusted local executable over stdio,
or supply a message transport with `withClient`. No direct Template Haskell
or HTTP dependencies.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Data.Aeson (object, (.=))
import Data.Text (Text)
import MCP.Client

main :: IO ()
main = withStdioClient "simple-example" [] $ \client -> do
  print . map toolDefinitionName =<< listTools client
  print =<< callTool client "get_value" (object ["key" .= ("answer" :: Text)])
```

The example assumes the mcp-server key-value executable is on PATH. The
child inherits your environment and stderr. Choose the executable and
arguments yourself and only run trusted programs. Use a threaded runtime
(`-threaded`) for concurrent calls.

## Session behaviour

The client offers 2025-11-25 and accepts that version, 2025-06-18, 2025-03-26
or 2024-11-05 during initialization. An unknown revision raises
`UnsupportedVersion`. The client does not implement stateless 2026-07-28
sessions, roots, sampling or elicitation. It answers ping and returns
method-not-found for unsupported incoming requests.

List functions follow cursors. Use `getPrompt`, `readResource`, `complete`
or `callTool` to invoke a supported method. Inspect `serverInfo` for
capabilities. Protocol failures throw `ClientError`. A tool execution failure
is a normal response with `toolsCallIsError = Just True`. Unexpected
input-required results raise `InputRequired` with the original payload.

Calls can overlap. A 30-second per-request timeout is configurable through
`withStdioClientOptions`. Cancelling a waiting thread or timing out queues a
best-effort cancellation (except during initialization). It cannot undo work
already performed. `readNotification` consumes a queue of the 256 most recent
notifications. Older entries are discarded on overflow.

Keep calls inside the callback. Closing the connection wakes pending calls.
The stdio bracket closes stdin and gives the child one second to exit before
process cleanup. A custom transport owns its own resources and should provide
interruptible reads and writes.

Use `callToolWithTimeout` to change the deadline for one call in microseconds.
Messages still queued at shutdown, including cancellation notifications, may
be dropped. On POSIX the process runs in its own group. After the EOF grace
period the client sends SIGTERM, allows another half second, then sends SIGKILL
if needed and waits for its child. Processes that detach into other groups
are outside this lifecycle. On Windows cleanup targets only the direct child.
The Windows cleanup path has not been tested.
