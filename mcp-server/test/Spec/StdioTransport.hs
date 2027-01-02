{-# LANGUAGE OverloadedStrings #-}

-- | Runs the stdio transport over the process's own stdin and stdout, which
-- are pointed at temporary files for the duration of a test.
module Spec.StdioTransport (spec) where

import Control.Exception (bracket)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Lazy.Char8 as BSLC
import Data.Text (Text)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import MCP.Server
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO
import Test.Hspec

-- | Answers every tool call with an error naming the tool it was asked for.
echoingServer :: McpServerHandlers
echoingServer = noHandlers
  { tools = Just
      ( \_ -> pure []
      , \_ name _ -> pure (Left (UnknownTool name))
      )
  }

-- | Serve the given stdin contents, returning what was written to stdout.
-- stdin starts out decoding with the given encoding, as it would under a
-- locale that uses it.
serveStdin :: StdioConfig -> TextEncoding -> BSL.ByteString -> IO BSL.ByteString
serveStdin config initialEncoding input =
  withTempFile $ \inputPath -> withTempFile $ \outputPath -> do
    BSL.writeFile inputPath input
    withFile inputPath ReadMode $ \inputHandle ->
      withFile outputPath WriteMode $ \outputHandle ->
        redirecting stdin inputHandle $ redirecting stdout outputHandle $ do
          hSetEncoding stdin initialEncoding
          runMcpServerStdioWithConfig config (McpServerInfo "T" "1" "") echoingServer
    BSL.readFile outputPath
  where
    withTempFile = bracket newTempFile removeFile
    newTempFile = do
      dir <- getTemporaryDirectory
      (path, handle) <- openTempFile dir "mcp-stdio"
      hClose handle
      pure path
    redirecting standard replacement action =
      bracket (hDuplicate standard) (restore standard) $ \_ ->
        hDuplicateTo replacement standard >> action
    restore standard saved = do
      hDuplicateTo saved standard
      hClose saved

spec :: Spec
spec = describe "Stdio transport" $ do
  it "rejects a malformed listen request before acknowledging a subscription" $ do
    (_, source) <- newMcpNotifier
    let config = defaultStdioConfig { stdioNotifications = Just source }
        request = object
          [ "jsonrpc" .= String "2.0", "id" .= (7 :: Int)
          , "method" .= String "subscriptions/listen"
          , "params" .= object ["_meta" .= object
              ["io.modelcontextprotocol/protocolVersion" .= String "2026-07-28"]]
          ]
    output <- serveStdin config utf8 (encode request <> "\n")
    case map decode (BSLC.lines output) of
      [Just (Object response)] -> do
        KM.lookup "id" response `shouldBe` Just (Number 7)
        Just (Object err) <- pure (KM.lookup "error" response)
        KM.lookup "code" err `shouldBe` Just (Number (-32602))
      _ -> expectationFailure (show output)

  it "reads requests as UTF-8 whatever encoding the locale gives stdin" $ do
    let toolName = "Zoë 🎉" :: Text
        request = object
          [ "jsonrpc" .= ("2.0" :: Text)
          , "id" .= (1 :: Int)
          , "method" .= ("tools/call" :: Text)
          , "params" .= object ["name" .= toolName, "arguments" .= object []]
          ]
        response = object
          [ "jsonrpc" .= ("2.0" :: Text)
          , "id" .= (1 :: Int)
          , "error" .= object
              [ "code" .= (-32602 :: Int)
              , "message" .= ("Unknown tool: " <> toolName)
              ]
          ]
    output <- serveStdin defaultStdioConfig latin1 (encode request <> "\n")
    map eitherDecode (BSLC.lines output) `shouldBe` [Right response]
