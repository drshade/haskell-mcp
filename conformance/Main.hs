{-# LANGUAGE OverloadedStrings #-}

-- Exercise the public server API. Warp allocates a fresh loopback port and
-- closes the listener even if the upstream CLI fails.
module Main where

import Control.Concurrent (newEmptyMVar, putMVar, readMVar, threadDelay)
import Data.Aeson (Value(..), object, (.=), encode)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Lazy (toStrict)
import Data.Text.Lazy.Encoding (decodeUtf8)
import MCP.Server
import Network.Wai.Handler.Warp (testWithApplication)
import System.Environment (getArgs)
import System.Exit (exitWith)
import System.Process (rawSystem)

main :: IO ()
main = do
  args <- getArgs
  -- The origin allow-list needs the port Warp picks for this run.
  ready <- newEmptyMVar
  let serve req respond = do
        app <- readMVar ready
        app req respond
  result <- testWithApplication (pure serve) $ \port -> do
    (notifier, source) <- newMcpNotifier
    let origin = "http://127.0.0.1:" ++ show port
        config = defaultHttpConfig { httpAllowedOrigins = Just [T.pack origin]
                                   , httpNotifications = Just source }
        info = McpServerInfo "Haskell conformance server" "1" "Exercise the test fixtures."
    mcpApplication config info (handlers notifier) >>= putMVar ready
    rawSystem "conformance" (["server", "--url", origin ++ "/mcp"] ++ args)
  exitWith result

handlers :: McpNotifier -> McpServerHandlers
handlers notifier = noHandlers
  { tools = Just (\_ -> pure definitions, call)
  , resources = Just (\_ -> pure
      [mkResourceDefinition "test://static-text" "Text", mkResourceDefinition "test://static-binary" "Binary"], readFixture)
  , resourceTemplates = Just $ \_ -> pure [mkResourceTemplateDefinition "test://template/{id}/data" "Data"]
  , prompts = Just (\_ -> pure promptDefinitions, getFixture)
  , completions = Just $ \_ _ _ partial _ -> pure $ Right $
      completionResult (filter (T.isPrefixOf partial) ["testValue1", "testValue2"])
  }
  where
    fixtures = toolFixtures notifier
    definitions = [mkToolDefinition name name (schema (SchemaObject [] [])) | (name, _) <- fixtures]
    call ctx name _ = case lookup name fixtures of
      Nothing -> pure (Left (UnknownTool name))
      Just run -> Right <$> run ctx

-- One pixel PNG and a short silent PCM sample.
pixel :: Text
pixel = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="

image :: Content
image = ContentImage (ContentImageData pixel "image/png")

embedded :: URI -> Content
embedded uri = ContentEmbeddedResource (ResourceText uri "text/plain" "Embedded resource content for testing.")

readFixture :: ResourceReadHandler
readFixture _ uri = pure $ case T.pack (show uri) of
  "test://static-text" -> found $ ResourceText uri "text/plain" "This is the content of the static text resource."
  "test://static-binary" -> found $ ResourceBlob uri "image/png" pixel
  name | Just key <- T.stripPrefix "test://template/" name >>= T.stripSuffix "/data" ->
    found $ ResourceText uri "application/json" $ toStrict $ decodeUtf8 $ encode $
      object ["id" .= key, "templateTest" .= True, "data" .= ("Data for ID: " <> key)]
  name -> Left (ResourceNotFound name)
  where found = Right . Complete

promptDefinitions :: [PromptDefinition]
promptDefinitions =
  [ mkPromptDefinition name name [ArgumentDefinition key key True | key <- keys]
  | (name, keys) <- [ ("test_simple_prompt", [])
                    , ("test_prompt_with_arguments", ["arg1","arg2"])
                    , ("test_prompt_with_image", [])
                    , ("test_prompt_with_embedded_resource", ["resourceUri"])
                    , ("test_input_required_result_prompt", []) ] ]

getFixture :: PromptGetHandler
getFixture ctx name args = pure $ case name of
  "test_simple_prompt" -> messages [ContentText "This is a simple prompt for testing."]
  "test_prompt_with_arguments" -> messages [ContentText $
    "Prompt with arguments: arg1='" <> arg "arg1" <> "', arg2='" <> arg "arg2" <> "'"]
  "test_prompt_with_image" -> messages [image, ContentText "Please analyze the image above."]
  "test_prompt_with_embedded_resource" | Just uri <- parseURI (T.unpack (arg "resourceUri")) ->
    messages [embedded uri, ContentText "Please process the embedded resource above."]
  "test_input_required_result_prompt"
    | Map.null (clientInputResponses ctx) -> Right $ InputRequired
        (Map.singleton "user_context" (form "context" (SchemaString Nothing))) (Just "context")
    | otherwise -> messages [ContentText (answer ctx)]
  _ -> Left (InvalidPromptName name)
  where
    arg key = Map.findWithDefault "" key args
    messages = Right . Complete . PromptResult Nothing . map (PromptMessage RoleUser)

form :: Text -> SchemaType -> InputRequest
form key ty = ElicitForm ("Enter " <> key) (schema (SchemaObject [(key, schema ty)] [key]))

answer :: ClientContext -> Text
answer ctx = T.intercalate " " (map render (Map.elems (clientInputResponses ctx)))
  where
    render (ElicitResponse _ (Just fields)) = T.intercalate " " [s | String s <- Map.elems fields]
    render (ElicitResponse _ Nothing) = "No response"
    render (RawInputResponse value) = toStrict (decodeUtf8 (encode value))

toolFixtures :: McpNotifier -> [(Text, ClientContext -> IO (Outcome ToolResult))]
toolFixtures notifier =
  [ ("test_trigger_tool_change", \_ -> notifyToolsListChanged notifier >> done)
  , ("test_trigger_prompt_change", \_ -> notifyPromptsListChanged notifier >> done)
  , ("test_simple_text", respond [ContentText "This is a simple text response for testing."])
  , ("test_image_content", respond [image])
  , ("test_audio_content", respond [ContentAudio (ContentAudioData
      "UklGRiYAAABXQVZFZm10IBAAAAABAAEAQB8AAIA+AAACABAAZGF0YQIAAAAAAA==" "audio/wav")])
  , ("test_embedded_resource", respond [resource "test://embedded-resource"])
  , ("test_multiple_content_types", respond [ContentText "Multiple content types test:", image, resource "test://mixed-content-resource"])
  , ("test_error_handling", \_ -> pure $ Complete $ toolError "This tool intentionally returns an error for testing")
  , ("test_tool_with_progress", \ctx -> do
        mapM_ (\n -> reportProgress ctx n (Just 100) Nothing >> threadDelay 50000) [0,50,100]
        done)
  , ("test_tool_with_logging", logged)
  , ("test_logging_tool", logged)
  , ("test_streaming_elicitation", request [user])
  , ("test_missing_capability", request [sampling])
  , ("test_input_required_result_elicitation", \ctx ->
        if Map.member "user_name" (clientInputResponses ctx)
          then respond [ContentText ("Hello, " <> answer ctx <> "!")] ctx
          else request [user] ctx)
  , ("test_input_required_result_sampling", request [sampling])
  , ("test_input_required_result_list_roots", request [roots])
  , ("test_input_required_result_multiple_inputs", request inputs)
  , ("test_input_required_result_request_state", \ctx ->
        if clientRequestState ctx == Just "waiting" && Map.member "confirm" (clientInputResponses ctx)
          then respond [ContentText "state-ok"] ctx
          else request [confirm] ctx)
  , ("test_input_required_result_tampered_state", request [confirm])
  , ("test_input_required_result_capabilities", \ctx ->
       request (filter (clientSupportsInput ctx . snd) inputs) ctx)
  , ("test_input_required_result_multi_round", multiRound)
  ]
  where
    respond xs _ = pure (Complete (toolResult xs))
    done = pure (Complete (toolResult [ContentText "Done"]))
    logged ctx = do
      mapM_ (\msg -> logToClient ctx LogInfo (String msg) >> threadDelay 50000)
        ["Tool execution started", "Tool processing data", "Tool execution completed"]
      done
    resource name = case parseURI name of
      Just uri -> embedded uri
      Nothing -> error "Invalid fixture URI"
    inputs = [user, ("greeting", snd sampling), roots]
    user = ("user_name", form "name" (SchemaString Nothing))
    confirm = ("confirm", form "ok" SchemaBoolean)
    roots = ("client_roots", RawInputRequest "roots/list" (object []))
    sampling = ("capital_question", RawInputRequest "sampling/createMessage" $ object
      ["maxTokens" .= (100 :: Int), "messages" .= [PromptMessage RoleUser (ContentText "What is the capital of France?")]])
    request requests ctx
      | null requests = done
      | Map.null (clientInputResponses ctx) = pure (InputRequired (Map.fromList requests) (Just "waiting"))
      | all (\(key, _) -> Map.member key (clientInputResponses ctx)) requests = respond [ContentText (answer ctx)] ctx
      | otherwise = pure (Complete (toolError "Incomplete input responses"))
    multiRound ctx = case clientRequestState ctx of
      Nothing -> pure $ InputRequired (Map.singleton "step1" (snd user)) (Just "name")
      Just "name" -> pure $ InputRequired (Map.singleton "step2" (form "color" (SchemaString Nothing))) (Just (answer ctx <> " "))
      Just previous -> respond [ContentText (previous <> answer ctx)] ctx
