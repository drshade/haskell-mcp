{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Concurrent (threadDelay)
#ifndef mingw32_HOST_OS
import Control.Exception (bracket)
import qualified Data.Text as T
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode(..))
import System.IO.Error (isDoesNotExistError)
import System.Posix.Process (exitImmediately, forkProcess, getProcessID)
import System.Posix.Signals
#endif
import Control.Concurrent.Async (concurrently)
import Control.Exception (throwIO, try)
import Control.Monad (unless, void)
import Data.Aeson hiding (defaultOptions)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Text (Text)
import MCP.Client
import MCP.Protocol.JsonRpc
import System.Environment (getArgs, getExecutablePath, lookupEnv)
import System.IO
import System.Timeout (timeout)

check :: Bool -> IO ()
check ok = unless ok (fail "client assertion failed")

send :: ToJSON a => a -> IO ()
send = BL.putStrLn . encode

receive :: IO JsonRpcMessage
receive = BS.getLine >>= either fail pure . eitherDecodeStrict'

child :: String -> IO ()
child mode = do
  hSetBuffering stdout LineBuffering
  JsonRpcMessageRequest initReq <- receive
#ifndef mingw32_HOST_OS
  name <- T.pack . show <$> getProcessID
  if mode == "stubborn" then void (installHandler sigTERM Ignore Nothing) else pure ()
#else
  let name = "test" :: Text
#endif
  check (requestMethod initReq == "initialize")
  let version = if mode == "bad" then "unknown" else "2025-11-25" :: Text
  send $ makeSuccessResponse (requestId initReq) $ object
    [ "protocolVersion" .= version, "capabilities" .= object ["tools" .= object []]
    , "serverInfo" .= object ["name" .= name, "version" .= ("1" :: Text)] ]
  case mode of
    "bad" -> pure ()
    "abort" -> void (BS.hGetContents stdin)
#ifndef mingw32_HOST_OS
    'w':':':marker -> do
      void receive
      void $ forkProcess $ do
        let finish = writeFile marker "terminated" >> exitImmediately ExitSuccess
        void (installHandler sigTERM (CatchOnce finish) Nothing)
        send (makeNotification "ready" Nothing)
        threadDelay 10000000
      void (BS.hGetContents stdin)
#endif
    "stubborn" -> threadDelay 10000000
    _ -> respond mode

respond :: String -> IO ()
respond mode = do
    JsonRpcMessageNotification initialized <- receive
    check (notificationMethod initialized == "notifications/initialized")
    JsonRpcMessageRequest a <- receive
    let ok = send . makeSuccessResponse (requestId a)
    case mode of
      "eof" -> void receive
      "null-id" -> send (makeErrorResponse RequestIdNull (JsonRpcError (-32700) "bad JSON" Nothing))
      "override" -> do
        JsonRpcMessageNotification n <- receive
        check (notificationMethod n == "notifications/cancelled")
        JsonRpcMessageRequest b <- receive
        threadDelay 100000
        send (makeSuccessResponse (requestId b) (object []))
      "timeout" -> do
        JsonRpcMessageNotification n <- receive
        check (notificationMethod n == "notifications/cancelled")
        ok (object [])
        JsonRpcMessageRequest b <- receive
        send (makeSuccessResponse (requestId b) (object []))
      "unsupported" -> ok (object ["resultType" .= ("input_required" :: Text)])
      "malformed" -> putStrLn "{"
      "remote" -> send (makeErrorResponse (requestId a) (JsonRpcError (-32601) "missing" Nothing))
      "concurrent" -> do
        JsonRpcMessageRequest b <- receive
        let result r = case requestMethod r of
              "prompts/list" -> object ["prompts" .= ([] :: [Value])]
              _ -> object ["tools" .= ([] :: [Value])]
        send (makeSuccessResponse (requestId b) (result b))
        ok (result a)
      "pages" -> do
        send (makeSuccessResponse (RequestIdText "unknown") (object []))
        send (makeNotification "notifications/tools/list_changed" Nothing)
        send (JsonRpcRequest "2.0" (RequestIdText "s") "ping" Nothing)
        JsonRpcMessageResponse pong <- receive
        check (responseResult pong == Just (object []))
        send (JsonRpcRequest "2.0" (RequestIdNumber 7) "sampling/createMessage" Nothing)
        JsonRpcMessageResponse refused <- receive
        check ((errorCode <$> responseError refused) == Just (-32601))
        let page name = [object ["name" .= (name :: Text), "inputSchema" .= object []]]
        ok (object ["tools" .= page "first", "nextCursor" .= ("opaque" :: Text)])
        JsonRpcMessageRequest b <- receive
        check (requestParams b == Just (object ["cursor" .= ("opaque" :: Text)]))
        send (makeSuccessResponse (requestId b) (object ["tools" .= page "second"]))
      _ -> fail "unknown mode"

tests :: IO ()
tests = do
  exe <- getExecutablePath
  let run mode = withStdioClientOptions defaultOptions
        { requestTimeoutMicros = if mode == "timeout" then 500000 else 3000000 } exe [mode]
  run "pages" $ \c -> do
    tools <- listTools c
    check (map toolDefinitionName tools == ["first","second"])
    n <- readNotification c
    check (notificationMethod n == "notifications/tools/list_changed")
  run "concurrent" $ \c -> do
    (ts,ps) <- concurrently (listTools c) (listPrompts c)
    check (null ts && null ps)
  run "eof" $ \c -> do
    replies <- concurrently (try (ping c)) (try (ping c))
    check (replies == (Left SessionClosed, Left SessionClosed))
  run "timeout" $ \c -> do
    r <- try (ping c)
    check (r == Left (RequestTimeout "ping"))
    ping c
  Left (UnsupportedVersion "unknown") <- try (run "bad" ping)
  Left (InputRequired _) <- try (run "unsupported" listTools)
  Left (InvalidMessage _) <- try (run "malformed" ping)
  Left (RemoteError _) <- try (run "remote" ping)
  Left SessionClosed <- try (run "abort" (\_ -> throwIO SessionClosed))
  Left (RemoteError (JsonRpcError (-32700) "bad JSON" Nothing)) <- try (run "null-id" ping)
  run "override" $ \c -> do
    Left (RequestTimeout "tools/call") <- try (callToolWithTimeout 20000 c "slow" (object []))
    ping c
#ifndef mingw32_HOST_OS
  pid <- run "stubborn" (pure . read . T.unpack . serverName . initRespServerInfo . serverInfo)
  Left err <- try (signalProcess nullSignal pid)
  check (isDoesNotExistError err)
  -- A wrapper exits on EOF, leaving its child in the same process group.
  tmp <- getTemporaryDirectory
  bracket (openTempFile tmp "mcp-wrapper") (removeFile . fst) $ \(marker, handle) -> do
    hClose handle
    run ("w:" ++ marker) $ \c -> do
      ready <- readNotification c
      check (notificationMethod ready == "ready")
    check . (== "terminated") =<< readFile marker
#endif
  lookupEnv "MCP_SIMPLE_EXAMPLE" >>= mapM_ (\path -> withStdioClient path [] $ \c -> do
    tools <- listTools c
    check (length tools == 2)
    let key = "test" :: Text
    void $ callTool c "set_value" (object ["key" .= key, "value" .= key])
    r <- callTool c "get_value" (object ["key" .= key])
    check (toolsCallContent r == [ContentText key]))

main :: IO ()
main = getArgs >>= \args -> case args of
  [mode] -> child mode
  _ -> timeout 20000000 tests >>= maybe (fail "test timeout") pure
