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
  roundTrip (PromptsGetResponse Nothing [PromptMessage RoleUser (ContentText "ok")] Nothing)
  roundTrip (CompleteRequest (CompletionRefPrompt "a") "b" "v" mempty)
  roundTrip (makeSuccessResponse (RequestIdNumber 4) Null)
  roundTrip (makeErrorResponse (RequestIdText "request") (JsonRpcError (-1) "error" Nothing))
