{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Request and response payloads for each MCP method, and the protocol
-- revisions this library supports.
module MCP.Protocol.Messages
  ( -- * MCP Protocol Messages
    InitializeRequest(..)
  , InitializeResponse(..)
  , InitializedNotification(..)
  , PingRequest(..)
  , PongResponse(..)

    -- * Prompts Protocol
  , PromptsListRequest(..)
  , PromptsListResponse(..)
  , PromptsGetRequest(..)
  , PromptsGetResponse(..)
  , PromptMessage(..)
  , MessageRole(..)

    -- * Resources Protocol
  , ResourcesListRequest(..)
  , ResourcesListResponse(..)
  , ResourcesReadRequest(..)
  , ResourcesReadResponse(..)
  , ResourcesTemplatesListRequest(..)
  , ResourcesTemplatesListResponse(..)

    -- * Completion Protocol
  , CompleteRequest(..)
  , CompleteResponse(..)

    -- * Tools Protocol
  , ToolsListRequest(..)
  , ToolsListResponse(..)
  , ToolsCallRequest(..)
  , ToolsCallResponse(..)

    -- * Common Types
  , ListChangedNotification(..)

    -- * Protocol Functions
  , protocolVersion
  , supportedVersions
  , modernVersions
  , allVersions
  ) where

import           Data.Aeson
import           Data.Aeson.Types (Parser)
import           Data.Map         (Map)
import           Data.Text        (Text)
import qualified Data.Text        as T
import           GHC.Generics     (Generic)
import           MCP.Protocol.Types

-- | The newest /legacy/ (initialize-handshake) revision the server
-- advertises by default. Used as the fallback when an initializing client
-- proposes a version this library does not recognise — deliberately capped
-- at the newest legacy revision: a client that sends @initialize@ is legacy
-- by definition and must not be promised the stateless 2026-07-28 semantics.
protocolVersion :: Text
protocolVersion = "2025-11-25"

-- | Legacy (initialize-handshake) revisions whose wire format for the basic
-- tool/resource/prompt operations this library implements is identical.
-- The server echoes back any of these a client proposes (see
-- 'MCP.Server.Handlers.validateProtocolVersion'), satisfying the spec
-- requirement that a supported version be answered with the same version.
--
-- Ordered newest-first.
supportedVersions :: [Text]
supportedVersions =
  [ "2025-11-25"
  , "2025-06-18"
  , "2025-03-26"
  , "2024-11-05"
  ]

-- | Modern (stateless, per-request @_meta@) revisions this library
-- implements. Requests declaring one of these are served with modern
-- semantics: @resultType@, cacheability fields, and @serverInfo@ in result
-- @_meta@.
modernVersions :: [Text]
modernVersions =
  [ "2026-07-28"
  ]

-- | Every revision this library implements, newest first — what
-- @server\/discover@ and @UnsupportedProtocolVersionError@ report.
allVersions :: [Text]
allVersions = modernVersions ++ supportedVersions


-- | Initialize request
data InitializeRequest = InitializeRequest
  { initProtocolVersion :: Text
  , initCapabilities    :: Value
  , initClientInfo      :: Value
  } deriving (Show, Eq, Generic)

instance FromJSON InitializeRequest where
  parseJSON = withObject "InitializeRequest" $ \o -> InitializeRequest
    <$> o .: "protocolVersion"
    <*> o .: "capabilities"
    <*> o .: "clientInfo"

-- | Initialize response
data InitializeResponse = InitializeResponse
  { initRespProtocolVersion :: Text
  , initRespCapabilities    :: ServerCapabilities
  , initRespServerInfo      :: McpServerInfo
  } deriving (Show, Eq, Generic)

instance ToJSON InitializeResponse where
  toJSON resp = object $
    [ "protocolVersion" .= initRespProtocolVersion resp
    , "capabilities" .= initRespCapabilities resp
    , "serverInfo" .= object
        [ "name" .= serverName info
        , "version" .= serverVersion info
        ]
    ] ++ [ "instructions" .= serverInstructions info | not (T.null (serverInstructions info)) ]
    where
      info = initRespServerInfo resp

-- | Initialized notification (no parameters)
data InitializedNotification = InitializedNotification
  deriving (Show, Eq, Generic)

instance FromJSON InitializedNotification where
  parseJSON _ = return InitializedNotification

-- | Ping request (no parameters)
data PingRequest = PingRequest
  deriving (Show, Eq, Generic)

instance FromJSON PingRequest where
  parseJSON _ = return PingRequest

-- | Pong response (empty object)
data PongResponse = PongResponse
  deriving (Show, Eq, Generic)

instance ToJSON PongResponse where
  toJSON PongResponse = object []

-- | Prompts list request
data PromptsListRequest = PromptsListRequest
  { promptsListCursor :: Maybe Text
  } deriving (Show, Eq, Generic)

instance FromJSON PromptsListRequest where
  parseJSON = withObject "PromptsListRequest" $ \o -> PromptsListRequest <$> o .:? "cursor"

instance ToJSON PromptsListRequest where
  toJSON (PromptsListRequest c) = object (maybe [] (\v -> ["cursor" .= v]) c)

data PromptsListResponse = PromptsListResponse
  { promptsListPrompts :: [PromptDefinition]
  , promptsListNextCursor :: Maybe Text
  } deriving (Show, Eq, Generic)

instance ToJSON PromptsListResponse where
  toJSON resp = object $
    [ "prompts" .= promptsListPrompts resp
    ] ++ maybe [] (\c -> ["nextCursor" .= c]) (promptsListNextCursor resp)

instance FromJSON PromptsListResponse where
  parseJSON = withObject "PromptsListResponse" $ \o -> PromptsListResponse
    <$> o .: "prompts" <*> o .:? "nextCursor"

-- | Prompts get request
data PromptsGetRequest = PromptsGetRequest
  { promptsGetName      :: Text
  , promptsGetArguments :: Maybe (Map Text Value)
  } deriving (Show, Eq, Generic)

instance FromJSON PromptsGetRequest where
  parseJSON = withObject "PromptsGetRequest" $ \o -> PromptsGetRequest
    <$> o .: "name"
    <*> o .:? "arguments"

-- | Prompts get response (2025-06-18 enhanced)
data PromptsGetResponse = PromptsGetResponse
  { promptsGetDescription :: Maybe Text
  , promptsGetMessages    :: [PromptMessage]
  , promptsGetMeta        :: Maybe Value  -- New _meta field for additional metadata
  } deriving (Show, Eq, Generic)

instance ToJSON PromptsGetResponse where
  toJSON resp = object $
    [ "messages" .= promptsGetMessages resp
    ] ++ maybe [] (\d -> ["description" .= d]) (promptsGetDescription resp)
      ++ maybe [] (\m -> ["_meta" .= m]) (promptsGetMeta resp)

-- | Resources list request
data ResourcesListRequest = ResourcesListRequest
  { resourcesListCursor :: Maybe Text
  } deriving (Show, Eq, Generic)

instance FromJSON ResourcesListRequest where
  parseJSON = withObject "ResourcesListRequest" $ \o -> ResourcesListRequest <$> o .:? "cursor"

instance ToJSON ResourcesListRequest where
  toJSON (ResourcesListRequest c) = object (maybe [] (\v -> ["cursor" .= v]) c)

data ResourcesListResponse = ResourcesListResponse
  { resourcesListResources :: [ResourceDefinition]
  , resourcesListNextCursor :: Maybe Text
  } deriving (Show, Eq, Generic)

instance ToJSON ResourcesListResponse where
  toJSON resp = object $
    [ "resources" .= resourcesListResources resp
    ] ++ maybe [] (\c -> ["nextCursor" .= c]) (resourcesListNextCursor resp)

instance FromJSON ResourcesListResponse where
  parseJSON = withObject "ResourcesListResponse" $ \o -> ResourcesListResponse
    <$> o .: "resources" <*> o .:? "nextCursor"

-- | Resources read request
data ResourcesReadRequest = ResourcesReadRequest
  { resourcesReadUri :: URI
  } deriving (Show, Eq, Generic)

instance FromJSON ResourcesReadRequest where
  parseJSON = withObject "ResourcesReadRequest" $ \o -> do
    uriText <- o .: "uri"
    case parseURI uriText of
      Just uri -> return $ ResourcesReadRequest uri
      Nothing  -> fail "Invalid URI"

-- | Resources read response
data ResourcesReadResponse = ResourcesReadResponse
  { resourcesReadContents :: [ResourceContent]
  } deriving (Show, Eq, Generic)

instance ToJSON ResourcesReadResponse where
  toJSON resp = object
    [ "contents" .= resourcesReadContents resp
    ]

data ResourcesTemplatesListRequest = ResourcesTemplatesListRequest
  { resourcesTemplatesListCursor :: Maybe Text
  } deriving (Show, Eq, Generic)

instance FromJSON ResourcesTemplatesListRequest where
  parseJSON = withObject "ResourcesTemplatesListRequest" $ \o -> ResourcesTemplatesListRequest <$> o .:? "cursor"

instance ToJSON ResourcesTemplatesListRequest where
  toJSON (ResourcesTemplatesListRequest c) = object (maybe [] (\v -> ["cursor" .= v]) c)

data ResourcesTemplatesListResponse = ResourcesTemplatesListResponse
  { resourcesTemplatesList :: [ResourceTemplateDefinition]
  , resourcesTemplatesListNextCursor :: Maybe Text
  } deriving (Show, Eq, Generic)

instance ToJSON ResourcesTemplatesListResponse where
  toJSON resp = object $
    [ "resourceTemplates" .= resourcesTemplatesList resp
    ] ++ maybe [] (\c -> ["nextCursor" .= c]) (resourcesTemplatesListNextCursor resp)

instance FromJSON ResourcesTemplatesListResponse where
  parseJSON = withObject "ResourcesTemplatesListResponse" $ \o -> ResourcesTemplatesListResponse
    <$> o .: "resourceTemplates" <*> o .:? "nextCursor"

-- | Completion request (completion/complete)
data CompleteRequest = CompleteRequest
  { completeRef             :: CompletionRef
  , completeArgumentName    :: Text
  , completeArgumentValue   :: Text
  , completeContextArgs     :: Map Text Text
  } deriving (Show, Eq, Generic)

instance FromJSON CompleteRequest where
  parseJSON = withObject "CompleteRequest" $ \o -> do
    refObj <- o .: "ref"
    ref <- withObject "CompletionRef"
      (\r -> do
        refType <- r .: "type" :: Parser Text
        case refType of
          "ref/prompt"   -> CompletionRefPrompt <$> r .: "name"
          "ref/resource" -> CompletionRefResource <$> r .: "uri"
          _              -> fail $ "Unknown completion ref type: " ++ T.unpack refType)
      refObj
    argument <- o .: "argument"
    (name, value) <- withObject "argument"
      (\a -> (,) <$> a .: "name" <*> a .: "value")
      argument
    ctx <- o .:? "context"
    ctxArgs <- case ctx of
      Nothing -> pure mempty
      Just c  -> withObject "context" (\co -> co .:? "arguments" .!= mempty) c
    pure $ CompleteRequest ref name value ctxArgs

-- | Completion response
data CompleteResponse = CompleteResponse
  { completeResult :: CompletionResult
  } deriving (Show, Eq, Generic)

instance ToJSON CompleteResponse where
  toJSON (CompleteResponse res) = object
    [ "completion" .= object
        ([ "values" .= take 100 (completionValues res) ]
          ++ maybe [] (\t -> ["total" .= t]) (completionTotal res)
          ++ maybe [] (\h -> ["hasMore" .= h]) (completionHasMore res))
    ]

-- | Tools list request
data ToolsListRequest = ToolsListRequest
  { toolsListCursor :: Maybe Text
  } deriving (Show, Eq, Generic)

instance FromJSON ToolsListRequest where
  parseJSON = withObject "ToolsListRequest" $ \o -> ToolsListRequest <$> o .:? "cursor"

instance ToJSON ToolsListRequest where
  toJSON (ToolsListRequest c) = object (maybe [] (\v -> ["cursor" .= v]) c)

data ToolsListResponse = ToolsListResponse
  { toolsListTools :: [ToolDefinition]
  , toolsListNextCursor :: Maybe Text
  } deriving (Show, Eq, Generic)

instance ToJSON ToolsListResponse where
  toJSON resp = object $
    [ "tools" .= toolsListTools resp
    ] ++ maybe [] (\c -> ["nextCursor" .= c]) (toolsListNextCursor resp)

instance FromJSON ToolsListResponse where
  parseJSON = withObject "ToolsListResponse" $ \o -> ToolsListResponse
    <$> o .: "tools" <*> o .:? "nextCursor"

-- | Tools call request
data ToolsCallRequest = ToolsCallRequest
  { toolsCallName      :: Text
  , toolsCallArguments :: Maybe (Map Text Value)
  } deriving (Show, Eq, Generic)

instance FromJSON ToolsCallRequest where
  parseJSON = withObject "ToolsCallRequest" $ \o -> ToolsCallRequest
    <$> o .: "name"
    <*> o .:? "arguments"

-- | Tools call response (2025-06-18 enhanced)
data ToolsCallResponse = ToolsCallResponse
  { toolsCallContent           :: [Content]
  , toolsCallIsError           :: Maybe Bool
  , toolsCallStructuredContent :: Maybe Value  -- ^ structuredContent (2025-06-18+)
  , toolsCallMeta              :: Maybe Value
  } deriving (Show, Eq, Generic)

instance ToJSON ToolsCallResponse where
  toJSON resp = object $
    [ "content" .= toolsCallContent resp
    ] ++ maybe [] (\e -> ["isError" .= e]) (toolsCallIsError resp)
      ++ maybe [] (\s -> ["structuredContent" .= s]) (toolsCallStructuredContent resp)
      ++ maybe [] (\m -> ["_meta" .= m]) (toolsCallMeta resp)

-- | List changed notification
data ListChangedNotification = ListChangedNotification
  deriving (Show, Eq, Generic)

instance ToJSON ListChangedNotification where
  toJSON ListChangedNotification = object []

instance ToJSON InitializeRequest where
  toJSON (InitializeRequest v caps info) = object
    ["protocolVersion" .= v, "capabilities" .= caps, "clientInfo" .= info]

instance FromJSON InitializeResponse where
  parseJSON = withObject "InitializeResponse" $ \o -> do
    info <- o .: "serverInfo"
    instructions <- o .:? "instructions"
    server <- withObject "serverInfo" (\i -> McpServerInfo
      <$> i .: "name" <*> i .: "version"
      <*> maybe (i .:? "instructions" .!= "") pure instructions) info
    InitializeResponse <$> o .: "protocolVersion" <*> o .: "capabilities" <*> pure server

instance ToJSON InitializedNotification where
  toJSON _ = object []

instance ToJSON PingRequest where
  toJSON _ = object []

instance FromJSON PongResponse where
  parseJSON = withObject "PongResponse" $ \_ -> pure PongResponse

instance FromJSON ListChangedNotification where
  parseJSON = withObject "ListChangedNotification" $ \_ -> pure ListChangedNotification

instance ToJSON ToolsCallRequest where
  toJSON (ToolsCallRequest name args) = object $
    ["name" .= name] ++ maybe [] (\a -> ["arguments" .= a]) args

instance FromJSON ToolsCallResponse where
  parseJSON = withObject "ToolsCallResponse" $ \o -> ToolsCallResponse
    <$> o .: "content" <*> o .:? "isError" <*> o .:? "structuredContent" <*> o .:? "_meta"

instance ToJSON PromptsGetRequest where
  toJSON (PromptsGetRequest name args) = object $
    ["name" .= name] ++ maybe [] (\a -> ["arguments" .= a]) args

instance FromJSON PromptsGetResponse where
  parseJSON = withObject "PromptsGetResponse" $ \o -> PromptsGetResponse
    <$> o .:? "description" <*> o .: "messages" <*> o .:? "_meta"

instance ToJSON ResourcesReadRequest where
  toJSON (ResourcesReadRequest uri) = object ["uri" .= show uri]

instance FromJSON ResourcesReadResponse where
  parseJSON = withObject "ResourcesReadResponse" $ \o -> ResourcesReadResponse <$> o .: "contents"

instance ToJSON CompleteRequest where
  toJSON (CompleteRequest ref name value args) = object
    [ "ref" .= case ref of
        CompletionRefPrompt n -> object ["type" .= ("ref/prompt" :: Text), "name" .= n]
        CompletionRefResource u -> object ["type" .= ("ref/resource" :: Text), "uri" .= u]
    , "argument" .= object ["name" .= name, "value" .= value]
    , "context" .= object ["arguments" .= args]
    ]

instance FromJSON CompleteResponse where
  parseJSON = withObject "CompleteResponse" $ \o -> do
    completion <- o .: "completion"
    CompleteResponse <$> withObject "completion" (\c -> CompletionResult
      <$> c .: "values" <*> c .:? "total" <*> c .:? "hasMore") completion
