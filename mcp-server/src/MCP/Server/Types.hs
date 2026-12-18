{-# LANGUAGE DeriveFunctor     #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The library's core types: the content, results, definitions and JSON
-- Schemas that handlers produce, the handler signatures themselves, and the
-- server information and capabilities advertised to clients.
module MCP.Server.Types
  ( -- * Content Types
    Content(..)
  , ContentImageData(..)
  , ContentAudioData(..)
  , ResourceContent(..)

    -- * Metadata Types
  , Annotations(..)
  , defaultAnnotations
  , ToolAnnotations(..)
  , defaultToolAnnotations
  , Icon(..)
  , icon
  , LogLevel(..)

    -- * Handler Result Types
  , ToolResult(..)
  , toolResult
  , toolError
  , ToToolResult(..)
  , ToolOutput(..)
  , PromptResult(..)
  , ToPromptResult(..)
  , PromptMessage(..)
  , MessageRole(..)

    -- * URI Utilities
  , parseURI
  , URI

    -- * Error Types
  , Error(..)

    -- * Schema Types
  , Schema(..)
  , SchemaType(..)
  , schema
  , describedSchema

    -- * Definition Types
  , PromptDefinition(..)
  , mkPromptDefinition
  , ResourceDefinition(..)
  , mkResourceDefinition
  , ResourceTemplateDefinition(..)
  , mkResourceTemplateDefinition
  , ToolDefinition(..)
  , mkToolDefinition
  , ArgumentDefinition(..)

    -- * Completion Types
  , CompletionRef(..)
  , CompletionResult(..)
  , completionResult

    -- * Server Types
  , McpServerInfo(..)
  , McpServerHandlers(..)
  , noHandlers
  , ClientContext(..)
  , anonymousContext
  , CacheHints(..)
  , defaultCacheHints
  , NotificationSupport(..)
  , noNotificationSupport
  , ServerCapabilities(..)
  , PromptCapabilities(..)
  , ResourceCapabilities(..)
  , ToolCapabilities(..)
  , CompletionCapabilities(..)
  , LoggingCapabilities(..)

    -- * Asking the client for input
  , Outcome(..)
  , InputRequest(..)
  , InputResponse(..)
  , ElicitAction(..)
  , clientSupportsInput

    -- * Handler Types
  , PromptListHandler
  , PromptGetHandler
  , ResourceListHandler
  , ResourceReadHandler
  , ResourceTemplateListHandler
  , ToolListHandler
  , ToolCallHandler
  , CompletionHandler

    -- * Basic Types
  , PromptName
  , ToolName
  , ArgumentName
  , ArgumentValue
  ) where

import           Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import           Data.Map         (Map)
import           Data.Maybe       (catMaybes, listToMaybe)
import           Data.Text        (Text)
import           GHC.Generics     (Generic)
import           MCP.Protocol.Types

-- | The full result of a tool call.
--
-- Tool /execution/ failures belong in the result with 'toolResultIsError'
-- set (so the model can see what went wrong and react); JSON-RPC errors are
-- reserved for protocol-level failures such as unknown tools or malformed
-- arguments.
data ToolResult = ToolResult
  { toolResultContent    :: [Content]
  , toolResultStructured :: Maybe Value  -- ^ structuredContent (2025-06-18+)
  , toolResultIsError    :: Bool
  , toolResultMeta       :: Maybe Value
  } deriving (Show, Eq, Generic)

-- | A successful tool result with the given content blocks.
toolResult :: [Content] -> ToolResult
toolResult content = ToolResult
  { toolResultContent = content
  , toolResultStructured = Nothing
  , toolResultIsError = False
  , toolResultMeta = Nothing
  }

-- | A failed tool execution: the message is reported to the model with
-- @isError: true@ rather than as a JSON-RPC error.
toolError :: Text -> ToolResult
toolError msg = (toolResult [ContentText msg]) { toolResultIsError = True }

-- | Types a tool handler may return. Returning plain 'Content' (or 'Text')
-- keeps simple handlers simple; return a full t'ToolResult' for multiple
-- content blocks, structured content, or execution errors.
class ToToolResult a where
  toToolResult :: a -> ToolResult

instance ToToolResult ToolResult where
  toToolResult = id

instance ToToolResult Content where
  toToolResult c = toolResult [c]

-- | Concatenates content; a merged result is an error if any element is
-- ('toolResultIsError' is OR-ed), and the first present @structuredContent@
-- and @_meta@ are kept.
instance ToToolResult a => ToToolResult [a] where
  toToolResult xs = ToolResult
    { toolResultContent = concatMap toolResultContent rs
    , toolResultStructured = firstJust (map toolResultStructured rs)
    , toolResultIsError = any toolResultIsError rs
    , toolResultMeta = firstJust (map toolResultMeta rs)
    }
    where rs = map toToolResult xs

instance ToToolResult Text where
  toToolResult = toToolResult . ContentText

firstJust :: [Maybe a] -> Maybe a
firstJust = listToMaybe . catMaybes

-- | What a tool handler derived with
-- 'MCP.Server.Derive.deriveToolHandlerWithOutput' returns: a typed value
-- that the derivation serializes into @structuredContent@ (matching the
-- derived @outputSchema@), or one of the escape hatches.
data ToolOutput o
  = ToolOutput o
    -- ^ A structured value. Per the spec's recommendation, the serialized
    -- JSON is also returned as a text content block for clients that
    -- predate structured output.
  | ToolOutputWith [Content] o
    -- ^ A structured value with caller-supplied content blocks (no
    -- automatic text block).
  | ToolOutputError Text
    -- ^ An execution failure, reported with @isError@ (see 'toolError').
  | ToolOutputRaw ToolResult
    -- ^ Full control: return this t'ToolResult' as-is, with no structured
    -- content implied.
  deriving (Show, Eq)

-- | The full result of a prompts/get request: an optional description and
-- a conversation of one or more messages.
data PromptResult = PromptResult
  { promptResultDescription :: Maybe Text
  , promptResultMessages    :: [PromptMessage]
  } deriving (Show, Eq, Generic)

-- | Types a prompt handler may return. Plain 'Content' (or 'Text') becomes a
-- single user message; return t'PromptResult' or @[t'PromptMessage']@ for
-- multi-message conversations or assistant roles.
class ToPromptResult a where
  toPromptResult :: a -> PromptResult

instance ToPromptResult PromptResult where
  toPromptResult = id

instance ToPromptResult PromptMessage where
  toPromptResult m = PromptResult Nothing [m]

-- | Concatenates messages and keeps the first present description.
instance ToPromptResult a => ToPromptResult [a] where
  toPromptResult xs = PromptResult
    (firstJust (map promptResultDescription rs))
    (concatMap promptResultMessages rs)
    where rs = map toPromptResult xs

instance ToPromptResult Content where
  toPromptResult c = toPromptResult (PromptMessage RoleUser c)

instance ToPromptResult Text where
  toPromptResult = toPromptResult . ContentText

-- | MCP protocol errors
data Error
  = InvalidPromptName Text
  | MissingRequiredParams Text
  | ResourceNotFound Text
  | InternalError Text
  | UnknownTool Text
  | InvalidRequest Text
  | MethodNotFound Text
  | InvalidParams Text
  deriving (Show, Eq, Generic)

instance ToJSON Error where
  toJSON err = object
    [ "code" .= errorCode err
    , "message" .= errorMessage err
    ]
    where
      errorCode :: Error -> Int
      errorCode (InvalidPromptName _)     = -32602
      errorCode (MissingRequiredParams _) = -32602
      errorCode (ResourceNotFound _)      = -32602
      errorCode (InternalError _)         = -32603
      errorCode (UnknownTool _)           = -32602
      errorCode (InvalidRequest _)        = -32600
      errorCode (MethodNotFound _)        = -32601
      errorCode (InvalidParams _)         = -32602

      errorMessage :: Error -> Text
      errorMessage (InvalidPromptName msg) = "Invalid prompt name: " <> msg
      errorMessage (MissingRequiredParams msg) = "Missing required parameters: " <> msg
      errorMessage (ResourceNotFound msg) = "Resource not found: " <> msg
      errorMessage (InternalError msg) = "Internal error: " <> msg
      errorMessage (UnknownTool msg) = "Unknown tool: " <> msg
      errorMessage (InvalidRequest msg) = "Invalid request: " <> msg
      errorMessage (MethodNotFound msg) = "Method not found: " <> msg
      errorMessage (InvalidParams msg) = "Invalid parameters: " <> msg

-- | Per-request context passed to every handler, so handlers can behave
-- differently depending on who is calling.
data ClientContext = ClientContext
  { clientToken     :: Maybe Text   -- ^ Authenticated bearer token, if any.
  , clientPrincipal :: Maybe Value  -- ^ Application-defined principal returned by
                                    --   the transport's authorization callback
                                    --   (e.g. a role). 'Nothing' when
                                    --   authentication is disabled.
  , clientProtocolVersion :: Maybe Text
      -- ^ The protocol revision the request declared in its @_meta@
      --   (modern, 2026-07-28+ clients). 'Nothing' for legacy clients that
      --   negotiated via @initialize@.
  , clientInfo :: Maybe Value
      -- ^ The client's self-reported identity from request @_meta@
      --   (modern clients), for display/logging only.
  , clientCapabilities :: Maybe Value
      -- ^ The client's declared capabilities from request @_meta@
      --   (modern clients).
  , reportProgress :: Double -> Maybe Double -> Maybe Text -> IO ()
      -- ^ Report progress for this request: current progress (which must
      --   increase with each call), an optional total, and an optional
      --   human-readable message. A no-op when the request carried no
      --   @progressToken@, so handlers can call it unconditionally. Stop
      --   reporting once the handler returns; avoid flooding.
  , logToClient :: LogLevel -> Value -> IO ()
      -- ^ Send a log message to this request's client
      --   (@notifications\/message@). A no-op unless the request declared
      --   @io.modelcontextprotocol\/logLevel@ (the spec forbids emitting
      --   otherwise); messages below the declared level are dropped.
  , clientInputResponses :: Map Text InputResponse
      -- ^ On a retry after 'InputRequired': the client's answers, keyed as
      --   the handler keyed its requests. Only answers to the requests that
      --   round issued are passed on; anything else the client sends is
      --   ignored. Empty otherwise. Only the latest round's answers arrive;
      --   carry earlier ones in the state.
  , clientRequestState :: Maybe Text
      -- ^ On a retry after 'InputRequired': the state the handler returned,
      --   verified and decrypted by the library. 'Nothing' otherwise.
  }

-- | A context carrying no transport- or request-level information: what
-- handlers see for legacy stdio requests.
anonymousContext :: ClientContext
anonymousContext = ClientContext
  { clientToken = Nothing
  , clientPrincipal = Nothing
  , clientProtocolVersion = Nothing
  , clientInfo = Nothing
  , clientCapabilities = Nothing
  , reportProgress = \_ _ _ -> pure ()
  , logToClient = \_ _ -> pure ()
  , clientInputResponses = mempty
  , clientRequestState = Nothing
  }

-- | Cacheability hints stamped onto modern (2026-07-28+) list/read results,
-- which require @ttlMs@ and @cacheScope@ fields.
data CacheHints = CacheHints
  { cacheTtlMs       :: Int   -- ^ Freshness hint in milliseconds.
  , cacheScopePublic :: Bool  -- ^ 'True' allows shared intermediaries to
                              --   cache the response (@\"public\"@);
                              --   'False' is @\"private\"@.
  } deriving (Show, Eq)

-- | Conservative defaults: no caching (@ttlMs = 0@), private scope.
defaultCacheHints :: CacheHints
defaultCacheHints = CacheHints
  { cacheTtlMs = 0
  , cacheScopePublic = False
  }

-- | What change-notification delivery the serving transport offers, which
-- decides the @listChanged@\/@subscribe@ capabilities each era advertises.
data NotificationSupport = NotificationSupport
  { supportsLegacyPush :: Bool
      -- ^ The transport can push unsolicited notifications to legacy
      --   (initialize-handshake) clients — true for stdio with a configured
      --   notification source; never for HTTP (this library dropped the
      --   deprecated GET SSE stream legacy delivery relied on).
  , supportsListen :: Bool
      -- ^ @subscriptions\/listen@ (2026-07-28) is served.
  } deriving (Show, Eq)

-- | No notification delivery at all: nothing extra is advertised.
noNotificationSupport :: NotificationSupport
noNotificationSupport = NotificationSupport
  { supportsLegacyPush = False
  , supportsListen = False
  }

-- | What a handler that may ask the client for input produces
-- (@tools\/call@, @prompts\/get@ and @resources\/read@, the requests the
-- specification allows to do so).
--
-- 'InputRequired' answers the request with an @input_required@ result:
-- the client gathers the requested input and retries the request, and the
-- handler then sees the answers in 'clientInputResponses' and its state in
-- 'clientRequestState'. The library protects the state (see
-- "MCP.Server.RequestState"), so a handler can put anything in it.
data Outcome a
  = Complete a
    -- ^ The request is done.
  | InputRequired (Map Text InputRequest) (Maybe Text)
    -- ^ Requests for the client, keyed by ids the handler chooses (the
    --   same keys come back in 'clientInputResponses'), and state to
    --   receive back in 'clientRequestState' on the retry.
  deriving (Show, Eq, Functor)

-- | A request for the client to fulfil before retrying.
data InputRequest
  = ElicitForm Text Schema
    -- ^ Ask the user to fill in a form (@elicitation\/create@ in @form@
    --   mode): the message, and the schema of an object whose properties
    --   are strings, numbers, booleans or enumerations.
  | ElicitUrl Text URI
    -- ^ Send the user to a URL to complete an interaction out of band
    --   (@elicitation\/create@ in @url@ mode): the message and the URL.
  | RawInputRequest Text Value
    -- ^ Any other request, by method and params, such as
    --   @sampling\/createMessage@ or @roots\/list@ (both deprecated in
    --   2026-07-28).
  deriving (Show, Eq)

instance ToJSON InputRequest where
  toJSON (ElicitForm message requested) = object
    [ "method" .= ("elicitation/create" :: Text)
    , "params" .= object
        [ "mode" .= ("form" :: Text)
        , "message" .= message
        , "requestedSchema" .= requested
        ]
    ]
  toJSON (ElicitUrl message url) = object
    [ "method" .= ("elicitation/create" :: Text)
    , "params" .= object
        [ "mode" .= ("url" :: Text)
        , "message" .= message
        , "url" .= show url
        ]
    ]
  toJSON (RawInputRequest method params) = object
    [ "method" .= method
    , "params" .= params
    ]

-- | The client's answer to an 'InputRequest'.
data InputResponse
  = ElicitResponse ElicitAction (Maybe (Map Text Value))
    -- ^ The user's action, and the submitted form content when they
    --   accepted a form.
  | RawInputResponse Value
    -- ^ Any other result, such as a sampling or roots result.
  deriving (Show, Eq)

-- | How the user responded to an elicitation.
data ElicitAction
  = ElicitAccept   -- ^ Submitted the form, or confirmed the action
  | ElicitDecline  -- ^ Explicitly declined
  | ElicitCancel   -- ^ Dismissed without choosing
  deriving (Show, Eq, Ord, Enum, Bounded)

instance FromJSON InputResponse where
  parseJSON = withObject "InputResponse" $ \o ->
    case KM.lookup "action" o of
      Just (String a) | Just action <- lookup a actions ->
        ElicitResponse action <$> o .:? "content"
      _ -> pure (RawInputResponse (Object o))
    where
      actions =
        [ ("accept", ElicitAccept)
        , ("decline", ElicitDecline)
        , ("cancel", ElicitCancel)
        ]

-- | Whether the client making this request can fulfil an input request:
-- it must speak a revision with multi round-trip requests (2026-07-28+)
-- and have declared the matching capability. Elicitation is declared per
-- mode; an empty @elicitation@ capability means @form@ only.
clientSupportsInput :: ClientContext -> InputRequest -> Bool
clientSupportsInput ctx request = case clientProtocolVersion ctx of
  Nothing -> False
  Just _  -> case request of
    ElicitForm _ _ -> elicitForm
    ElicitUrl _ _  -> elicitUrl
    RawInputRequest "elicitation/create" params
      | modeOf params == Just "url" -> elicitUrl
      | otherwise                   -> elicitForm
    RawInputRequest "sampling/createMessage" _ -> declared "sampling"
    RawInputRequest "roots/list" _             -> declared "roots"
    RawInputRequest _ _                        -> False
  where
    caps = case clientCapabilities ctx of
      Just (Object o) -> o
      _               -> KM.empty
    declared key = KM.member key caps
    elicitation = case KM.lookup "elicitation" caps of
      Just (Object e) -> Just e
      _               -> Nothing
    elicitForm = case elicitation of
      Just e -> KM.member "form" e || not (KM.member "url" e)
      Nothing -> False
    elicitUrl = maybe False (KM.member "url") elicitation
    modeOf (Object p) = case KM.lookup "mode" p of
      Just (String m) -> Just m
      _               -> Nothing
    modeOf _ = Nothing

-- | List the available prompts (@prompts\/list@). Every handler receives
-- the request's t'ClientContext' as its first argument.
--
-- Prompt arguments are string-valued per the MCP specification; tool
-- arguments are full JSON values.
type PromptListHandler = ClientContext -> IO [PromptDefinition]
-- | Render a prompt from its name and arguments (@prompts\/get@).
type PromptGetHandler = ClientContext -> PromptName -> Map Text Text -> IO (Either Error (Outcome PromptResult))

-- | List the available resources (@resources\/list@).
type ResourceListHandler = ClientContext -> IO [ResourceDefinition]
-- | Read a resource by URI (@resources\/read@).
type ResourceReadHandler = ClientContext -> URI -> IO (Either Error (Outcome ResourceContent))
-- | List the resource templates (@resources\/templates\/list@).
type ResourceTemplateListHandler = ClientContext -> IO [ResourceTemplateDefinition]

-- | List the available tools (@tools\/list@).
type ToolListHandler = ClientContext -> IO [ToolDefinition]
-- | Call a tool by name with its JSON arguments (@tools\/call@).
type ToolCallHandler = ClientContext -> ToolName -> Map Text Value -> IO (Either Error (Outcome ToolResult))

-- | Completion handler: given what is being completed ('CompletionRef'), the
-- argument name, the partial value typed so far, and any already-resolved
-- sibling arguments, produce ranked suggestions.
type CompletionHandler = ClientContext -> CompletionRef -> ArgumentName -> Text -> Map Text Text -> IO (Either Error CompletionResult)

-- | Server handlers
data McpServerHandlers = McpServerHandlers
  { prompts           :: Maybe (PromptListHandler, PromptGetHandler)
  , resources         :: Maybe (ResourceListHandler, ResourceReadHandler)
  , resourceTemplates :: Maybe ResourceTemplateListHandler
      -- ^ Parameterized resources (@resources\/templates\/list@). Template
      --   URIs are read through the 'ResourceReadHandler' in 'resources' —
      --   configure both, or template reads have nothing to serve them
      --   (a templates-only configuration still answers @resources\/list@
      --   with an empty list so the advertised capability stays honest).
  , tools             :: Maybe (ToolListHandler, ToolCallHandler)
  , completions       :: Maybe CompletionHandler
      -- ^ Argument autocompletion (@completion\/complete@) for prompts and
      --   resource templates.
  }

-- | Handlers for a server that supports nothing — record-update the features
-- you provide, so adding new handler slots to the library does not break
-- your construction.
noHandlers :: McpServerHandlers
noHandlers = McpServerHandlers
  { prompts = Nothing
  , resources = Nothing
  , resourceTemplates = Nothing
  , tools = Nothing
  , completions = Nothing
  }
