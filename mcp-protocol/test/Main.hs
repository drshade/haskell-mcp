{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (unless)
import Data.Aeson
import MCP.Protocol.JsonRpc
import MCP.Protocol.Messages
import MCP.Protocol.Types

roundTrip :: (Eq a, FromJSON a, ToJSON a, Show a) => a -> IO ()
roundTrip x = unless (eitherDecode (encode x) == Right x) (fail (show x))

main :: IO ()
main = do
  let raw = object ["type" .= String "object", "$defs" .= object [], "x-extension" .= True]
  Success schema' <- pure (fromJSON raw)
  let tool = mkToolDefinition "search" "Find things" schema'
  unless (toJSON schema' == raw) (fail "lost schema keyword")
  roundTrip (ToolsListResponse [tool] (Just "cursor"))
  roundTrip (ToolsListRequest Nothing)
  roundTrip (ToolsCallResponse [ContentText "value"] (Just False) (Just raw) Nothing)
  roundTrip (InitializeRequest protocolVersion (object []) raw)
  let greeting = InitializeResponse protocolVersion (ServerCapabilities Nothing Nothing Nothing Nothing Nothing)
        . McpServerInfo "server" "1.0"
      identity = object ["name" .= String "server", "version" .= String "1.0"]
      initialized fields = object (["protocolVersion" .= protocolVersion, "capabilities" .= object [], "serverInfo" .= identity] ++ fields)
  roundTrip (greeting "Read me")
  unless (toJSON (greeting "Read me") == initialized ["instructions" .= String "Read me"]) (fail "instructions placement")
  unless (toJSON (greeting "") == initialized []) (fail "empty instructions")
  roundTrip (PromptsGetResponse Nothing [PromptMessage RoleUser (ContentText "ok")] Nothing)
  roundTrip (CompleteRequest (CompletionRefPrompt "a") "b" "v" mempty)
  roundTrip (makeSuccessResponse (RequestIdNumber 4) Null)
  roundTrip (makeErrorResponse (RequestIdText "request") (JsonRpcError (-1) "error" Nothing))
  let unnamed = object ["name" .= String "minimal", "inputSchema" .= raw, "extra" .= True]
  Success minimal <- pure (fromJSON unnamed)
  unless (toolDefinitionDescription minimal == "") (fail "optional description")
  let resource = object ["uri" .= String "test://record", "text" .= String "ok"]
  Success body <- pure (fromJSON resource :: Result ResourceContent)
  unless (toJSON body == resource) (fail "optional mimeType")
  let annotated kind fields = object (["type" .= String kind, "annotations" .= object []] ++ fields)
      media = ["data" .= String "YQ==", "mimeType" .= String "application/octet-stream"]
      blocks = [annotated "text" ["text" .= String "ok"], annotated "image" media,
                annotated "audio" media, annotated "resource" ["resource" .= resource],
                annotated "resource_link" ["uri" .= String "test://x", "name" .= String "x"],
                object ["type" .= String "extension", "annotations" .= String "vendor", "custom" .= True]]
  Success contents <- pure (fromJSON (toJSON blocks) :: Result [Content])
  unless (toJSON contents == toJSON blocks) (fail "annotated content round trip")
