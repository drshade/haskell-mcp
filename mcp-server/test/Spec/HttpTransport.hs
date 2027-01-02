{-# LANGUAGE OverloadedStrings #-}

-- | Drive the Streamable HTTP transport in-process through the exported
-- WAI application, without Warp or a socket. The handler-level specs pin
-- what 'handleMcpMessage' answers; these pin what actually reaches an
-- HTTP client, which is the layer that used to lose a throwing handler
-- (a bare Warp 500 for single-JSON responses, a dropped connection for
-- SSE ones).
module Spec.HttpTransport (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (ErrorCall (..), finally, throwIO)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BSL
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import MCP.Server
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import Network.Wai.Internal (ResponseReceived (..))
import System.Timeout (timeout)
import Test.Hspec
import TestHelpers (testStateCodec)
import qualified Data.Map as Map

server :: McpServerHandlers
server = noHandlers
  { tools = Just
      ( \_ -> pure []
      , \ctx name _ -> case name of
          "boom" -> throwIO (ErrorCall "tool exploded")
          "ok"   -> pure $ Right $ Complete $ toToolResult ("fine" :: Text)
          "late" -> do
            reportProgress ctx 1 Nothing Nothing
            reportProgress ctx 2 Nothing Nothing
            pure $ Right $ InputRequired
              (Map.singleton "q" (RawInputRequest "sampling/createMessage" (object []))) Nothing
          "sample" -> pure $ Right $ InputRequired
            (Map.singleton "q" (RawInputRequest "sampling/createMessage" (object []))) Nothing
          "ask"  -> pure $ Right $ case Map.lookup "q" (clientInputResponses ctx) of
            Nothing -> InputRequired
              (Map.singleton "q" (ElicitForm "Sure?" (schema (SchemaObject [] []))))
              (Just "asked")
            Just _ -> Complete $ toToolResult
              ("answered after " <> maybe "nothing" id (clientRequestState ctx))
          _      -> pure $ Left $ UnknownTool name
      )
  }

app :: IO Wai.Application
app = mcpApplication defaultHttpConfig
        { httpAllowedOrigins = Nothing
        , httpStateCodec = Just testStateCodec  -- shared across 'post's
        }
        (McpServerInfo "T" "1" "") server

postRequest :: [HTTP.Header] -> Value -> IO Wai.Request
postRequest extraHeaders body = do
  chunks <- newIORef (BSL.toChunks (encode body))
  let nextChunk = atomicModifyIORef' chunks $ \cs -> case cs of
        []     -> ([], BS.empty)
        (c:cs') -> (cs', c)
      req = Wai.setRequestBodyChunks nextChunk Wai.defaultRequest
        { Wai.requestMethod = "POST"
        , Wai.rawPathInfo = "/mcp"
        , Wai.pathInfo = ["mcp"]
        , Wai.requestHeaders =
            ("Content-Type", "application/json")
              : ("Accept", "application/json, text/event-stream")
              : extraHeaders
        }
  pure req

-- | Collect the full response, whether single JSON or SSE.
post :: [HTTP.Header] -> Value -> IO (HTTP.Status, [HTTP.Header], BS.ByteString)
post extraHeaders body = do
  req <- postRequest extraHeaders body
  out <- newIORef mempty
  result <- newIORef Nothing
  application <- app
  _ <- application req $ \resp -> do
    let (status, headers, withBody) = Wai.responseToStream resp
    withBody $ \streamingBody ->
      streamingBody (\b -> modifyIORef' out (<> b)) (pure ())
    writeIORef result (Just (status, headers))
    pure ResponseReceived
  Just (status, headers) <- readIORef result
  bytes <- BSL.toStrict . B.toLazyByteString <$> readIORef out
  pure (status, headers, bytes)

toolCall :: Text -> [(Key, Value)] -> Value
toolCall name meta = object
  [ "jsonrpc" .= ("2.0" :: Text)
  , "id" .= (7 :: Int)
  , "method" .= ("tools/call" :: Text)
  , "params" .= object
      ([ "name" .= name, "arguments" .= object [] ]
        ++ [ "_meta" .= object meta | not (null meta) ])
  ]

-- | The JSON-RPC error (code, message) in a response body, or in the
-- last SSE data event of a streamed one.
errorIn :: BS.ByteString -> Maybe (Int, Text)
errorIn raw = do
  let payload = case [ BS.drop 6 l | l <- BS.split 10 raw, "data: " `BS.isPrefixOf` l ] of
        [] -> raw
        ls -> last ls
  Object o <- decodeStrict payload
  Object e <- KM.lookup "error" o
  Number c <- KM.lookup "code" e
  String m <- KM.lookup "message" e
  pure (round c, m)

-- | A modern tools/call of the "ask" tool, with extra params.
askCall :: [(Key, Value)] -> Value
askCall extra = object
  [ "jsonrpc" .= ("2.0" :: Text)
  , "id" .= (8 :: Int)
  , "method" .= ("tools/call" :: Text)
  , "params" .= object (
      [ "name" .= ("ask" :: Text)
      , "_meta" .= object
          [ "io.modelcontextprotocol/protocolVersion" .= ("2026-07-28" :: Text)
          , "io.modelcontextprotocol/clientCapabilities" .= object ["elicitation" .= object []]
          ]
      ] ++ extra)
  ]

modernHeaders :: Text -> [HTTP.Header]
modernHeaders name =
  [ ("MCP-Protocol-Version", "2026-07-28")
  , ("Mcp-Method", "tools/call")
  , ("Mcp-Name", TE.encodeUtf8 name)
  ]

resultIn :: BS.ByteString -> Maybe Object
resultIn raw = do
  Object o <- decodeStrict raw
  Object r <- KM.lookup "result" o
  pure r

spec :: Spec
spec = describe "HTTP transport (in-process WAI)" $ do
  let rejectsMissingMeta meta = do
        (status, headers, body) <- post (modernHeaders "ok") (toolCall "ok" meta)
        HTTP.statusCode status `shouldBe` 400
        lookup "Content-Type" headers `shouldBe` Just "application/json"
        fmap fst (errorIn body) `shouldBe` Just (-32602)
        (decodeStrict body >>= KM.lookup "id") `shouldBe` Just (Number 7)

  let versionHeader = [("MCP-Protocol-Version", "2026-07-28")]
  it "negotiates legacy initialize even with a modern version header" $ do
    (status, _, body) <- post versionHeader $ object
      [ "jsonrpc" .= String "2.0", "id" .= (1 :: Int), "method" .= String "initialize"
      , "params" .= object
          [ "protocolVersion" .= String "2026-07-28"
          , "capabilities" .= object []
          , "clientInfo" .= object ["name" .= String "test", "version" .= String "1"]
          ]
      ]
    HTTP.statusCode status `shouldBe` 200
    (resultIn body >>= KM.lookup "protocolVersion") `shouldBe` Just (String "2025-11-25")

  it "does not require request metadata on notifications or responses" $ do
    let accepted fields = do
          (status, _, _) <- post versionHeader (object (("jsonrpc" .= String "2.0") : fields))
          HTTP.statusCode status `shouldBe` 202
    accepted ["method" .= String "notifications/initialized"]
    accepted ["id" .= (1 :: Int), "result" .= object []]

  let discoverWith headerVersion = do
        let headers = [("MCP-Protocol-Version", headerVersion), ("Mcp-Method", "server/discover")]
            meta = object
              [ "io.modelcontextprotocol/protocolVersion" .= String "2099-01-01"
              , "io.modelcontextprotocol/clientCapabilities" .= object [] ]
        (status, _, body) <- post headers $ object
          [ "jsonrpc" .= String "2.0", "id" .= String "probe", "method" .= String "server/discover"
          , "params" .= object ["_meta" .= meta] ]
        HTTP.statusCode status `shouldBe` 400
        (decodeStrict body >>= KM.lookup "id") `shouldBe` Just (String "probe")
        pure body

  it "checks the version header against the body before negotiating support" $ do
    body <- discoverWith "2026-07-28"
    fmap fst (errorIn body) `shouldBe` Just (-32020)

  it "reports matching unsupported versions with negotiation data" $ do
    body <- discoverWith "2099-01-01"
    fmap fst (errorIn body) `shouldBe` Just (-32022)
    Just (Object response) <- pure (decodeStrict body)
    Just (Object err) <- pure (KM.lookup "error" response)
    Just (Object details) <- pure (KM.lookup "data" err)
    KM.lookup "requested" details `shouldBe` Just (String "2099-01-01")
    KM.member "supported" details `shouldBe` True

  it "uses the modern HTTP header to reject an absent _meta" $
    rejectsMissingMeta []

  it "recognises a padded modern version header even without _meta" $ do
    (status, _, body) <- post [("MCP-Protocol-Version", "2026-07-28 \t")] (toolCall "ok" [])
    HTTP.statusCode status `shouldBe` 400
    fmap fst (errorIn body) `shouldBe` Just (-32602)

  it "rejects a missing body version before committing to SSE" $
    rejectsMissingMeta ["progressToken" .= String "t", "io.modelcontextprotocol/clientCapabilities" .= object []]

  it "rejects missing capabilities before committing to SSE" $
    rejectsMissingMeta ["progressToken" .= String "t", "io.modelcontextprotocol/protocolVersion" .= String "2026-07-28"]

  let listResources meta = object
        [ "jsonrpc" .= String "2.0", "id" .= Number 7, "method" .= String "resources/list"
        , "params" .= object ["_meta" .= object (("progressToken" .= String "t") : meta)]
        ]
  it "returns 404 before opening SSE for an unimplemented modern method" $ do
    (status, headers, body) <- post (("Mcp-Method", "resources/list") : versionHeader) $
      listResources [ "io.modelcontextprotocol/protocolVersion" .= String "2026-07-28"
                    , "io.modelcontextprotocol/clientCapabilities" .= object [] ]
    HTTP.statusCode status `shouldBe` 404
    lookup "Content-Type" headers `shouldBe` Just "application/json"
    fmap fst (errorIn body) `shouldBe` Just (-32601)
    (decodeStrict body >>= KM.lookup "id") `shouldBe` Just (Number 7)

  it "keeps legacy method errors in the requested stream" $ do
    (status, headers, body) <- post [] (listResources [])
    HTTP.statusCode status `shouldBe` 200
    lookup "Content-Type" headers `shouldBe` Just "text/event-stream"
    fmap fst (errorIn body) `shouldBe` Just (-32601)

  let sampling = object ["sampling" .= object []]
      sample caps extra = post (modernHeaders "sample") $ toolCall "sample"
        (["io.modelcontextprotocol/protocolVersion" .= String "2026-07-28"
         ,"io.modelcontextprotocol/clientCapabilities" .= caps] ++ extra)
      missingSampling extra = do
        (status, headers, body) <- sample (object []) extra
        HTTP.statusCode status `shouldBe` 400
        lookup "Content-Type" headers `shouldBe` Just "application/json"
        fmap fst (errorIn body) `shouldBe` Just (-32021)
        Just (Object response) <- pure (decodeStrict body)
        KM.lookup "id" response `shouldBe` Just (Number 7)
        Just (Object err) <- pure (KM.lookup "error" response)
        KM.lookup "data" err `shouldBe` Just (object ["requiredCapabilities" .= sampling])

  it "rejects a missing sampling capability with HTTP 400" $
    missingSampling []

  it "rejects missing sampling before committing a requested progress stream" $
    missingSampling ["progressToken" .= String "p"]

  it "delivers progress in order before an in-band error on a committed stream" $ do
    (status, headers, body) <- post (modernHeaders "late") $ toolCall "late"
      [ "io.modelcontextprotocol/protocolVersion" .= String "2026-07-28"
      , "io.modelcontextprotocol/clientCapabilities" .= object []
      , "progressToken" .= String "p" ]
    HTTP.statusCode status `shouldBe` 200
    lookup "Content-Type" headers `shouldBe` Just "text/event-stream"
    let progress line = do
          Object o <- decodeStrict (BS.drop 6 line)
          Object params <- KM.lookup "params" o
          KM.lookup "progress" params
    map progress (filter ("data: " `BS.isPrefixOf`) (BS.split 10 body))
      `shouldBe` [Just (Number 1), Just (Number 2), Nothing]
    fmap fst (errorIn body) `shouldBe` Just (-32021)

  it "cancels the running handler when the first SSE write fails" $ do
    released <- newIORef False
    finished <- newIORef False
    callback <- newIORef Nothing
    let slow ctx _ _ = flip finally (writeIORef released True) $ do
          writeIORef callback (Just (reportProgress ctx 3 Nothing Nothing))
          reportProgress ctx 1 Nothing Nothing
          threadDelay 5000000
          writeIORef finished True
          pure $ Right $ Complete $ toToolResult ("late" :: Text)
        handlers = noHandlers { tools = Just (\_ -> pure [], slow) }
        disconnect response = do
          let (_, _, withBody) = Wai.responseToStream response
          withBody $ \send -> send (\_ -> ioError (userError "disconnect")) (pure ())
          pure ResponseReceived
    application <- mcpApplication defaultHttpConfig (McpServerInfo "T" "1" "") handlers
    req <- postRequest (modernHeaders "slow") $ toolCall "slow"
      [ "io.modelcontextprotocol/protocolVersion" .= String "2026-07-28"
      , "io.modelcontextprotocol/clientCapabilities" .= object []
      , "progressToken" .= String "p" ]
    application req disconnect `shouldThrow` anyIOException
    readIORef released `shouldReturn` True
    readIORef finished `shouldReturn` False
    -- A retained callback must not block on the abandoned one-place queue.
    Just emit <- readIORef callback
    timeout 1000000 (emit >> emit) `shouldReturn` Just ()

  it "requests input when sampling was declared" $ do
    (status, _, body) <- sample sampling []
    HTTP.statusCode status `shouldBe` 200
    (resultIn body >>= KM.lookup "resultType") `shouldBe` Just (String "input_required")

  it "carries a multi round-trip request across two POSTs" $ do
    (status1, _, body1) <- post (modernHeaders "ask") (askCall [])
    HTTP.statusCode status1 `shouldBe` 200
    let first = resultIn body1
    (first >>= KM.lookup "resultType") `shouldBe` Just (String "input_required")
    Just (String sealed) <- pure (first >>= KM.lookup "requestState")
    (status2, _, body2) <- post (modernHeaders "ask") $ askCall
      [ "inputResponses" .= object ["q" .= object ["action" .= ("accept" :: Text), "content" .= object []]]
      , "requestState" .= sealed
      ]
    HTTP.statusCode status2 `shouldBe` 200
    body2 `shouldSatisfy` ("answered after asked" `BS.isInfixOf`)

  it "answers a normal tool call with 200 and a result" $ do
    (status, _, body) <- post [] (toolCall "ok" [])
    HTTP.statusCode status `shouldBe` 200
    body `shouldSatisfy` ("\"fine\"" `BS.isInfixOf`)

  it "answers a throwing handler with 200 and a -32603 body (legacy, single-JSON)" $ do
    (status, headers, body) <- post [] (toolCall "boom" [])
    HTTP.statusCode status `shouldBe` 200
    lookup "Content-Type" headers `shouldBe` Just "application/json"
    fmap fst (errorIn body) `shouldBe` Just (-32603)
    fmap snd (errorIn body) `shouldSatisfy` maybe False (T.isInfixOf "tool exploded")

  it "answers a throwing handler inside the SSE stream (legacy, progressToken)" $ do
    (status, headers, body) <- post [] (toolCall "boom" ["progressToken" .= ("t1" :: Text)])
    HTTP.statusCode status `shouldBe` 200
    lookup "Content-Type" headers `shouldBe` Just "text/event-stream"
    body `shouldSatisfy` ("data: " `BS.isPrefixOf`)
    fmap fst (errorIn body) `shouldBe` Just (-32603)

  it "answers a throwing handler with a -32603 body (modern 2026-07-28)" $ do
    (status, _, body) <- post
      [ ("MCP-Protocol-Version", "2026-07-28")
      , ("Mcp-Method", "tools/call")
      , ("Mcp-Name", "boom")
      ]
      (toolCall "boom" [ "io.modelcontextprotocol/protocolVersion" .= String "2026-07-28"
                       , "io.modelcontextprotocol/clientCapabilities" .= object [] ])
    HTTP.statusCode status `shouldBe` 200
    fmap fst (errorIn body) `shouldBe` Just (-32603)
    -- an error carries no result envelope
    body `shouldSatisfy` (not . ("resultType" `BS.isInfixOf`))
