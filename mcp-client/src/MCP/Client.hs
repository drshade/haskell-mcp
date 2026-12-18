{-# LANGUAGE OverloadedStrings #-}
-- | Bracketed clients for the initialize-handshake MCP revisions.
module MCP.Client
  ( Client, ClientError(..), ClientOptions(..), defaultOptions
  , withStdioClient, withStdioClientOptions, Transport(..), withClient
  , serverInfo, readNotification, JsonRpcNotification(..), JsonRpcError(..)
  , ping, listTools, callTool, listResources, listResourceTemplates, readResource
  , listPrompts, getPrompt, complete
  , module MCP.Protocol.Types, InitializeResponse(..), ToolsCallResponse(..)
  , PromptsGetResponse(..), CompleteRequest(..)
  ) where

import Control.Exception (finally, throwIO)
import Control.Monad (unless, void)
import Data.Aeson hiding (defaultOptions)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Text (Text)
import MCP.Client.Session
import MCP.Protocol.JsonRpc (JsonRpcNotification(..), JsonRpcError(..))
import MCP.Protocol.Messages
import MCP.Protocol.Types
import System.IO
import System.IO.Error (catchIOError, isResourceVanishedError)
import System.Process
import System.Timeout (timeout)

data ClientOptions = ClientOptions
  { clientName :: Text
  , clientVersion :: Text
  , requestTimeoutMicros :: Int
  } deriving (Eq, Show)

defaultOptions :: ClientOptions
defaultOptions = ClientOptions "mcp-client" "0.1.0.0" 30000000

data Client = Client { session :: Session, serverInfo :: InitializeResponse }

-- | Use an existing transport. The caller owns its lifetime.
withClient :: ClientOptions -> Transport -> (Client -> IO a) -> IO a
withClient opts transport use = withSession transport (requestTimeoutMicros opts) $ \s -> do
  let info = object ["name" .= clientName opts, "version" .= clientVersion opts]
  hello <- request s "initialize" (InitializeRequest protocolVersion (object []) info)
  let version = initRespProtocolVersion hello
  unless (version `elem` supportedVersions) (throwIO (UnsupportedVersion version))
  notify s "notifications/initialized" InitializedNotification
  use (Client s hello)

-- | Start a trusted executable directly, with inherited environment and stderr.
withStdioClient :: FilePath -> [String] -> (Client -> IO a) -> IO a
withStdioClient = withStdioClientOptions defaultOptions

withStdioClientOptions :: ClientOptions -> FilePath -> [String] -> (Client -> IO a) -> IO a
withStdioClientOptions opts command args use =
  withCreateProcess child $ \input output _ ph -> case (input, output) of
    (Just hin, Just hout) -> do
      mapM_ (`hSetBinaryMode` True) [hin, hout]
      hSetBuffering hin NoBuffering
      let receive = do
            eof <- hIsEOF hout
            if eof then pure Nothing else do
              line <- BS.hGetLine hout
              Just <$> either (throwIO . InvalidMessage) pure (eitherDecodeStrict' line)
          send msg = BL.hPut hin (encode msg <> "\n")
          -- Give the server time to exit on EOF, then let withCreateProcess
          -- terminate and reap it if it failed to exit on its own.
          stop = do
            catchIOError (hClose hin) $ \e -> unless (isResourceVanishedError e) (ioError e)
            void (timeout 1000000 (waitForProcess ph))
      withClient opts (Transport receive send) use `finally` stop
    _ -> throwIO (TransportError "Missing stdio pipes")
  where
    child = (proc command args) { std_in = CreatePipe, std_out = CreatePipe, std_err = Inherit }

-- | Wait for a notification. Retains the latest 256, dropping older ones.
readNotification :: Client -> IO JsonRpcNotification
readNotification = nextNotification . session

ping :: Client -> IO ()
ping c = do
  PongResponse <- request (session c) "ping" PingRequest
  pure ()

-- Follow opaque cursors, failing on a loop rather than repeating pages.
pages :: (Maybe Text -> IO ([a], Maybe Text)) -> IO [a]
pages fetch = go Set.empty [] Nothing
  where
    go seen acc cursor = do
      (xs, next) <- fetch cursor
      case next of
        Nothing -> pure (concat (reverse (xs:acc)))
        Just t | t `Set.member` seen -> throwIO (RepeatedCursor t)
               | otherwise -> go (Set.insert t seen) (xs:acc) next

listTools :: Client -> IO [ToolDefinition]
listTools c = pages $ \cursor -> do
  ToolsListResponse xs next <- request (session c) "tools/list" (ToolsListRequest cursor)
  pure (xs, next)

-- | The arguments must form a JSON object. A tool execution error is a
-- normal result with 'toolsCallIsError' set. Protocol errors throw 'RemoteError'.
callTool :: Client -> Text -> Value -> IO ToolsCallResponse
callTool c name (Object args) =
  request (session c) "tools/call" (ToolsCallRequest name (Just (KM.toMapText args)))
callTool _ _ _ = throwIO (InvalidMessage "Tool arguments must be an object")

listResources :: Client -> IO [ResourceDefinition]
listResources c = pages $ \cursor -> do
  ResourcesListResponse xs next <- request (session c) "resources/list" (ResourcesListRequest cursor)
  pure (xs, next)

listResourceTemplates :: Client -> IO [ResourceTemplateDefinition]
listResourceTemplates c = pages $ \cursor -> do
  ResourcesTemplatesListResponse xs next <- request (session c) "resources/templates/list"
    (ResourcesTemplatesListRequest cursor)
  pure (xs, next)

readResource :: Client -> URI -> IO [ResourceContent]
readResource c uri = resourcesReadContents <$> request (session c) "resources/read" (ResourcesReadRequest uri)

listPrompts :: Client -> IO [PromptDefinition]
listPrompts c = pages $ \cursor -> do
  PromptsListResponse xs next <- request (session c) "prompts/list" (PromptsListRequest cursor)
  pure (xs, next)

getPrompt :: Client -> Text -> Map Text Text -> IO PromptsGetResponse
getPrompt c name args = request (session c) "prompts/get" (PromptsGetRequest name (Just (fmap String args)))

complete :: Client -> CompleteRequest -> IO CompletionResult
complete c r = completeResult <$> request (session c) "completion/complete" r
