{-# LANGUAGE DeriveFunctor     #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Shared MCP values and their wire representation.
module MCP.Protocol.Types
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

  , PromptMessage(..)
  , MessageRole(..)

    -- * URI Utilities
  , parseURI
  , URI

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
  , ServerCapabilities(..)
  , PromptCapabilities(..)
  , ResourceCapabilities(..)
  , ToolCapabilities(..)
  , CompletionCapabilities(..)
  , LoggingCapabilities(..)
    -- * Basic Types
  , PromptName
  , ToolName
  , ArgumentName
  , ArgumentValue
  ) where

import           Data.Aeson
import           Data.Aeson.Key   (fromText)
import qualified Data.Aeson.KeyMap as KM
import           Data.Aeson.Types (Pair, Parser)
import           Data.Maybe       (catMaybes)
import           Data.Text        (Text)
import qualified Data.Text        as T
import           GHC.Generics     (Generic)
import           Network.URI      (URI, parseURI)

-- | The name of a prompt, as in @prompts\/get@.
type PromptName = Text
-- | The name of a tool, as in @tools\/call@.
type ToolName = Text
-- | The name of a prompt or tool argument.
type ArgumentName = Text
-- | A prompt argument's value; prompt arguments are always strings.
type ArgumentValue = Text

-- | Content that can be returned by prompts, resources, and tools
data Content
  = ContentText Text
  | ContentImage ContentImageData
  | ContentAudio ContentAudioData
  | ContentEmbeddedResource ResourceContent
    -- ^ A resource embedded into the result, carrying its full contents
  | ContentResourceLink ResourceDefinition
    -- ^ A reference to a resource the client can read separately
  | ContentUnknown Object
    -- ^ A future or vendor-specific block, preserved without interpretation.
  | ContentAnnotated Annotations Content
    -- ^ A content block carrying t'Annotations'; the annotations are merged
    -- into the inner block's JSON object. Do not nest.
  deriving (Show, Eq, Generic)

instance ToJSON Content where
  toJSON (ContentText text) = object
    [ "type" .= ("text" :: Text)
    , "text" .= text
    ]
  toJSON (ContentImage img) = object
    [ "type" .= ("image" :: Text)
    , "data" .= contentImageData img
    , "mimeType" .= contentImageMimeType img
    ]
  toJSON (ContentAudio audio) = object
    [ "type" .= ("audio" :: Text)
    , "data" .= contentAudioData audio
    , "mimeType" .= contentAudioMimeType audio
    ]
  toJSON (ContentEmbeddedResource res) = object
    [ "type" .= ("resource" :: Text)
    , "resource" .= res
    ]
  toJSON (ContentResourceLink def) =
    case toJSON def of
      Object o -> Object (KM.insert "type" (String "resource_link") o)
      other    -> other
  toJSON (ContentUnknown o) = Object o
  toJSON (ContentAnnotated anns inner) =
    case toJSON inner of
      Object o -> Object (KM.insert "annotations" (toJSON anns) o)
      other    -> other

instance FromJSON Content where
  parseJSON = withObject "Content" $ \o -> do
    inner <- parseInner o
    case inner of
      ContentUnknown _ -> pure inner
      _ -> case KM.lookup "annotations" o of
        Just anns -> ContentAnnotated <$> parseJSON anns <*> pure inner
        Nothing   -> pure inner
    where
      parseInner o = do
        contentType <- o .: "type" :: Parser Text
        case contentType of
          "text" -> ContentText <$> o .: "text"
          "image" -> do
            imgData <- o .: "data"
            mimeType <- o .: "mimeType"
            return $ ContentImage $ ContentImageData imgData mimeType
          "audio" -> do
            audioData <- o .: "data"
            mimeType <- o .: "mimeType"
            return $ ContentAudio $ ContentAudioData audioData mimeType
          "resource" -> ContentEmbeddedResource <$> o .: "resource"
          "resource_link" -> ContentResourceLink <$> parseJSON (Object o)
          _ -> pure (ContentUnknown o)

-- | Optional hints on content blocks: who the content is for, how important
-- it is, and when it last changed (2025-03-26+).
data Annotations = Annotations
  { annotationsAudience     :: [MessageRole]  -- ^ Intended audience(s); omitted when empty
  , annotationsPriority     :: Maybe Double   -- ^ 0.0 (optional) … 1.0 (most important)
  , annotationsLastModified :: Maybe Text     -- ^ ISO 8601 timestamp
  } deriving (Show, Eq, Generic)

-- | No annotations set; record-update the ones you need.
defaultAnnotations :: Annotations
defaultAnnotations = Annotations
  { annotationsAudience = []
  , annotationsPriority = Nothing
  , annotationsLastModified = Nothing
  }

instance ToJSON Annotations where
  toJSON anns = object $
    (if null (annotationsAudience anns) then [] else ["audience" .= annotationsAudience anns])
    ++ maybe [] (\p -> ["priority" .= p]) (annotationsPriority anns)
    ++ maybe [] (\lm -> ["lastModified" .= lm]) (annotationsLastModified anns)

instance FromJSON Annotations where
  parseJSON = withObject "Annotations" $ \o -> Annotations
    <$> o .:? "audience" .!= []
    <*> o .:? "priority"
    <*> o .:? "lastModified"

-- | The payload of an image content block.
data ContentImageData = ContentImageData
  { contentImageData     :: Text  -- ^ base64-encoded image data
  , contentImageMimeType :: Text
  } deriving (Show, Eq, Generic)

-- | The payload of an audio content block.
data ContentAudioData = ContentAudioData
  { contentAudioData     :: Text  -- ^ base64-encoded audio data
  , contentAudioMimeType :: Text
  } deriving (Show, Eq, Generic)

-- | Resource content compliant with MCP specification
-- Must include uri and mimeType, with either text or blob data
data ResourceContent
  = ResourceText
      { resourceUri :: URI
      , resourceMimeType :: Text
      , resourceText :: Text
      }
  | ResourceBlob
      { resourceUri :: URI
      , resourceMimeType :: Text
      , resourceBlob :: Text  -- base64 encoded
      }
  deriving (Show, Eq, Generic)

instance ToJSON ResourceContent where
  toJSON (ResourceText uri mime text) = resourceValue uri mime ("text" .= text)
  toJSON (ResourceBlob uri mime blob) = resourceValue uri mime ("blob" .= blob)

-- An empty MIME type represents an omitted optional field.
resourceValue :: URI -> Text -> Pair -> Value
resourceValue uri mime payload = object $
  ["uri" .= show uri, payload] ++ ["mimeType" .= mime | not (T.null mime)]

instance FromJSON ResourceContent where
  parseJSON = withObject "ResourceContent" $ \o -> do
    uriText <- o .: "uri"
    mimeType <- o .:? "mimeType" .!= ""
    case parseURI uriText of
      Nothing -> fail "Invalid URI"
      Just uri -> do
        maybeText <- o .:? "text"
        maybeBlob <- o .:? "blob"
        case (maybeText, maybeBlob) of
          (Just text, Nothing) -> return $ ResourceText uri mimeType text
          (Nothing, Just blob) -> return $ ResourceBlob uri mimeType blob
          _ -> fail "ResourceContent must have either 'text' or 'blob' field"

-- | Message role for prompts
data MessageRole = RoleUser | RoleAssistant
  deriving (Show, Eq, Generic)

instance ToJSON MessageRole where
  toJSON RoleUser      = "user"
  toJSON RoleAssistant = "assistant"

instance FromJSON MessageRole where
  parseJSON = withText "MessageRole" $ \t -> case t of
    "user"      -> pure RoleUser
    "assistant" -> pure RoleAssistant
    _           -> fail $ "Unknown role: " ++ T.unpack t

-- | Behavioral hints on a tool (2025-03-26+): clients use these for
-- permission UX (e.g. auto-approving read-only tools). All hints are
-- advisory and default to unset.
data ToolAnnotations = ToolAnnotations
  { toolAnnotationsTitle      :: Maybe Text
  , toolReadOnlyHint          :: Maybe Bool  -- ^ The tool does not modify its environment
  , toolDestructiveHint       :: Maybe Bool  -- ^ The tool may perform destructive updates
  , toolIdempotentHint        :: Maybe Bool  -- ^ Repeated calls with the same arguments have no additional effect
  , toolOpenWorldHint         :: Maybe Bool  -- ^ The tool interacts with an open world of external entities
  } deriving (Show, Eq, Generic)

-- | No hints set; record-update the ones you need.
defaultToolAnnotations :: ToolAnnotations
defaultToolAnnotations = ToolAnnotations
  { toolAnnotationsTitle = Nothing
  , toolReadOnlyHint = Nothing
  , toolDestructiveHint = Nothing
  , toolIdempotentHint = Nothing
  , toolOpenWorldHint = Nothing
  }

instance ToJSON ToolAnnotations where
  toJSON anns = object $ concat
    [ maybe [] (\t -> ["title" .= t]) (toolAnnotationsTitle anns)
    , maybe [] (\b -> ["readOnlyHint" .= b]) (toolReadOnlyHint anns)
    , maybe [] (\b -> ["destructiveHint" .= b]) (toolDestructiveHint anns)
    , maybe [] (\b -> ["idempotentHint" .= b]) (toolIdempotentHint anns)
    , maybe [] (\b -> ["openWorldHint" .= b]) (toolOpenWorldHint anns)
    ]

-- | An icon a client may display for a tool, prompt or resource
-- (2025-11-25+).
data Icon = Icon
  { iconSrc      :: Text        -- ^ URI of the icon
  , iconMimeType :: Maybe Text
  , iconSizes    :: [Text]      -- ^ e.g. @[\"48x48\"]@; omitted when empty
  } deriving (Show, Eq, Generic)

-- | An icon with just a source URI.
icon :: Text -> Icon
icon src = Icon { iconSrc = src, iconMimeType = Nothing, iconSizes = [] }

-- | RFC 5424 log severities, least to most severe; the 'Ord' instance
-- follows severity, so @level >= threshold@ is the filtering test.
data LogLevel
  = LogDebug
  | LogInfo
  | LogNotice
  | LogWarning
  | LogError
  | LogCritical
  | LogAlert
  | LogEmergency
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)

logLevelText :: LogLevel -> Text
logLevelText l = case l of
  LogDebug     -> "debug"
  LogInfo      -> "info"
  LogNotice    -> "notice"
  LogWarning   -> "warning"
  LogError     -> "error"
  LogCritical  -> "critical"
  LogAlert     -> "alert"
  LogEmergency -> "emergency"

instance ToJSON LogLevel where
  toJSON = String . logLevelText

instance FromJSON LogLevel where
  parseJSON = withText "LogLevel" $ \t ->
    case lookup t [(logLevelText l, l) | l <- [minBound .. maxBound]] of
      Just l  -> pure l
      Nothing -> fail $ "Unknown log level: " ++ T.unpack t

instance ToJSON Icon where
  toJSON i = object $
    [ "src" .= iconSrc i ]
    ++ maybe [] (\m -> ["mimeType" .= m]) (iconMimeType i)
    ++ (if null (iconSizes i) then [] else ["sizes" .= iconSizes i])

instance FromJSON Icon where
  parseJSON = withObject "Icon" $ \o -> Icon
    <$> o .: "src"
    <*> o .:? "mimeType"
    <*> o .:? "sizes" .!= []

-- | Prompt message
data PromptMessage = PromptMessage
  { promptMessageRole    :: MessageRole
  , promptMessageContent :: Content
  } deriving (Show, Eq, Generic)

instance ToJSON PromptMessage where
  toJSON msg = object
    [ "role" .= promptMessageRole msg
    , "content" .= promptMessageContent msg
    ]

-- | A JSON Schema fragment: a shape plus an optional description.
data Schema = Schema
  { schemaDescription :: Maybe Text
  , schemaShape       :: SchemaType
  } deriving (Show, Eq, Generic)

-- | The shape of a JSON Schema fragment.
data SchemaType
  = SchemaString (Maybe [Text])
    -- ^ A string, optionally restricted to an enum of allowed values
  | SchemaInteger
  | SchemaNumber
  | SchemaBoolean
  | SchemaArray Schema
  | SchemaObject [(Text, Schema)] [Text]
    -- ^ Properties and the names of the required ones
  | SchemaRaw Object
    -- ^ JSON Schema keywords, serialized as given. An escape hatch for
    -- schemas the other shapes cannot express, such as @null@, @anyOf@,
    -- @$defs@ and @$ref@, or numeric bounds. The library does not check
    -- them; a tool's input schema must still describe an object.
  deriving (Show, Eq, Generic)

-- | A schema with no description.
schema :: SchemaType -> Schema
schema = Schema Nothing

-- | A schema with a description.
describedSchema :: Text -> SchemaType -> Schema
describedSchema desc = Schema (Just desc)

instance ToJSON Schema where
  -- The description comes last, so for raw keywords it replaces any
  -- description they contain.
  toJSON (Schema desc shape) = object $
    typeFields shape ++ maybe [] (\d -> ["description" .= d]) desc
    where
      typeFields :: SchemaType -> [Pair]
      typeFields (SchemaString enumVals) =
        [ "type" .= ("string" :: Text) ]
        ++ maybe [] (\vs -> ["enum" .= vs]) enumVals
      typeFields SchemaInteger = [ "type" .= ("integer" :: Text) ]
      typeFields SchemaNumber  = [ "type" .= ("number" :: Text) ]
      typeFields SchemaBoolean = [ "type" .= ("boolean" :: Text) ]
      typeFields (SchemaArray items) =
        [ "type" .= ("array" :: Text)
        , "items" .= items
        ]
      typeFields (SchemaObject props req) =
        [ "type" .= ("object" :: Text)
        , "properties" .= object (map (\(k, v) -> fromText k .= v) props)
        , "required" .= req
        ]
      typeFields (SchemaRaw keywords) = KM.toList keywords

-- | Prompt definition (2025-06-18 enhanced)
data PromptDefinition = PromptDefinition
  { promptDefinitionName        :: Text
  , promptDefinitionDescription :: Text
  , promptDefinitionArguments   :: [ArgumentDefinition]
  , promptDefinitionTitle       :: Maybe Text  -- New title field for human-friendly display
  , promptDefinitionIcons       :: [Icon]      -- ^ omitted when empty (2025-11-25+)
  } deriving (Show, Eq, Generic)

-- | A prompt definition with only the required fields set; record-update
-- the optional ones (constructing t'PromptDefinition' directly breaks when
-- fields are added).
mkPromptDefinition :: Text -> Text -> [ArgumentDefinition] -> PromptDefinition
mkPromptDefinition name description args = PromptDefinition
  { promptDefinitionName = name
  , promptDefinitionDescription = description
  , promptDefinitionArguments = args
  , promptDefinitionTitle = Nothing
  , promptDefinitionIcons = []
  }

instance ToJSON PromptDefinition where
  toJSON def = object $
    [ "name" .= promptDefinitionName def
    , "description" .= promptDefinitionDescription def
    , "arguments" .= promptDefinitionArguments def
    ] ++ maybe [] (\t -> ["title" .= t]) (promptDefinitionTitle def)
      ++ (if null (promptDefinitionIcons def) then [] else ["icons" .= promptDefinitionIcons def])

-- | Resource definition (2025-06-18 enhanced)
data ResourceDefinition = ResourceDefinition
  { resourceDefinitionURI         :: Text
  , resourceDefinitionName        :: Text
  , resourceDefinitionDescription :: Maybe Text
  , resourceDefinitionMimeType    :: Maybe Text
  , resourceDefinitionTitle       :: Maybe Text  -- New title field for human-friendly display
  , resourceDefinitionIcons       :: [Icon]      -- ^ omitted when empty (2025-11-25+)
  } deriving (Show, Eq, Generic)

-- | A resource definition with only the required fields set; record-update
-- the optional ones.
mkResourceDefinition :: Text -> Text -> ResourceDefinition
mkResourceDefinition uri name = ResourceDefinition
  { resourceDefinitionURI = uri
  , resourceDefinitionName = name
  , resourceDefinitionDescription = Nothing
  , resourceDefinitionMimeType = Nothing
  , resourceDefinitionTitle = Nothing
  , resourceDefinitionIcons = []
  }

instance ToJSON ResourceDefinition where
  toJSON def = object $
    [ "uri" .= resourceDefinitionURI def
    , "name" .= resourceDefinitionName def
    ] ++
    maybe [] (\d -> ["description" .= d]) (resourceDefinitionDescription def) ++
    maybe [] (\m -> ["mimeType" .= m]) (resourceDefinitionMimeType def) ++
    maybe [] (\t -> ["title" .= t]) (resourceDefinitionTitle def) ++
    (if null (resourceDefinitionIcons def) then [] else ["icons" .= resourceDefinitionIcons def])

instance FromJSON ResourceDefinition where
  parseJSON = withObject "ResourceDefinition" $ \o -> ResourceDefinition
    <$> o .: "uri"
    <*> o .: "name"
    <*> o .:? "description"
    <*> o .:? "mimeType"
    <*> o .:? "title"
    <*> o .:? "icons" .!= []

-- | Resource template definition: a parameterized resource identified by an
-- RFC 6570 URI template.
data ResourceTemplateDefinition = ResourceTemplateDefinition
  { resourceTemplateURITemplate :: Text
  , resourceTemplateName        :: Text
  , resourceTemplateDescription :: Maybe Text
  , resourceTemplateMimeType    :: Maybe Text
  , resourceTemplateTitle       :: Maybe Text
  , resourceTemplateIcons       :: [Icon]  -- ^ omitted when empty (2025-11-25+)
  } deriving (Show, Eq, Generic)

-- | A template definition with only the required fields set; record-update
-- the optional ones.
mkResourceTemplateDefinition :: Text -> Text -> ResourceTemplateDefinition
mkResourceTemplateDefinition uriTemplate name = ResourceTemplateDefinition
  { resourceTemplateURITemplate = uriTemplate
  , resourceTemplateName = name
  , resourceTemplateDescription = Nothing
  , resourceTemplateMimeType = Nothing
  , resourceTemplateTitle = Nothing
  , resourceTemplateIcons = []
  }

instance ToJSON ResourceTemplateDefinition where
  toJSON def = object $
    [ "uriTemplate" .= resourceTemplateURITemplate def
    , "name" .= resourceTemplateName def
    ] ++
    maybe [] (\d -> ["description" .= d]) (resourceTemplateDescription def) ++
    maybe [] (\m -> ["mimeType" .= m]) (resourceTemplateMimeType def) ++
    maybe [] (\t -> ["title" .= t]) (resourceTemplateTitle def) ++
    (if null (resourceTemplateIcons def) then [] else ["icons" .= resourceTemplateIcons def])

-- | What a completion request is completing an argument for.
data CompletionRef
  = CompletionRefPrompt Text    -- ^ @ref/prompt@: a prompt, by name
  | CompletionRefResource Text  -- ^ @ref/resource@: a resource URI or URI template
  deriving (Show, Eq, Generic)

-- | Completion suggestions for an argument value.
data CompletionResult = CompletionResult
  { completionValues  :: [Text]      -- ^ Suggestions ranked by relevance (max 100 are sent)
  , completionTotal   :: Maybe Int   -- ^ Optional total number of matches
  , completionHasMore :: Maybe Bool  -- ^ Whether more results exist beyond 'completionValues'
  } deriving (Show, Eq, Generic)

-- | A completion result with just the given suggestions.
completionResult :: [Text] -> CompletionResult
completionResult vals = CompletionResult
  { completionValues = vals
  , completionTotal = Nothing
  , completionHasMore = Nothing
  }

-- | Tool definition (2025-06-18 enhanced)
data ToolDefinition = ToolDefinition
  { toolDefinitionName         :: Text
  , toolDefinitionDescription  :: Text
  , toolDefinitionInputSchema  :: Schema
  , toolDefinitionOutputSchema :: Maybe Schema
  , toolDefinitionTitle        :: Maybe Text  -- New title field for human-friendly display
  , toolDefinitionAnnotations  :: Maybe ToolAnnotations  -- ^ behavioral hints (2025-03-26+)
  , toolDefinitionIcons        :: [Icon]                 -- ^ omitted when empty (2025-11-25+)
  } deriving (Show, Eq, Generic)

-- | A tool definition with only the required fields set; record-update the
-- optional ones.
mkToolDefinition :: Text -> Text -> Schema -> ToolDefinition
mkToolDefinition name description inputSchema = ToolDefinition
  { toolDefinitionName = name
  , toolDefinitionDescription = description
  , toolDefinitionInputSchema = inputSchema
  , toolDefinitionOutputSchema = Nothing
  , toolDefinitionTitle = Nothing
  , toolDefinitionAnnotations = Nothing
  , toolDefinitionIcons = []
  }

instance ToJSON ToolDefinition where
  toJSON def = object $
    [ "name" .= toolDefinitionName def
    , "description" .= toolDefinitionDescription def
    , "inputSchema" .= toolDefinitionInputSchema def
    ] ++ maybe [] (\s -> ["outputSchema" .= s]) (toolDefinitionOutputSchema def)
      ++ maybe [] (\t -> ["title" .= t]) (toolDefinitionTitle def)
      ++ maybe [] (\a -> ["annotations" .= a]) (toolDefinitionAnnotations def)
      ++ (if null (toolDefinitionIcons def) then [] else ["icons" .= toolDefinitionIcons def])

-- | Argument definition for prompts
data ArgumentDefinition = ArgumentDefinition
  { argumentDefinitionName        :: Text
  , argumentDefinitionDescription :: Text
  , argumentDefinitionRequired    :: Bool
  } deriving (Show, Eq, Generic)

instance ToJSON ArgumentDefinition where
  toJSON def = object
    [ "name" .= argumentDefinitionName def
    , "description" .= argumentDefinitionDescription def
    , "required" .= argumentDefinitionRequired def
    ]

-- | Server information
data McpServerInfo = McpServerInfo
  { serverName         :: Text
  , serverVersion      :: Text
  , serverInstructions :: Text
  } deriving (Show, Eq, Generic)

-- | Individual capability objects
data PromptCapabilities = PromptCapabilities
  { promptListChanged :: Maybe Bool
  } deriving (Show, Eq, Generic)

instance ToJSON PromptCapabilities where
  toJSON caps = object $ catMaybes
    [ fmap ("listChanged" .=) (promptListChanged caps)
    ]

-- | The @resources@ capability: whether the server supports subscriptions
-- and list-change notifications.
data ResourceCapabilities = ResourceCapabilities
  { resourceSubscribe   :: Maybe Bool
  , resourceListChanged :: Maybe Bool
  } deriving (Show, Eq, Generic)

instance ToJSON ResourceCapabilities where
  toJSON caps = object $ catMaybes
    [ fmap ("subscribe" .=) (resourceSubscribe caps)
    , fmap ("listChanged" .=) (resourceListChanged caps)
    ]

-- | The @tools@ capability: whether the server sends list-change
-- notifications.
data ToolCapabilities = ToolCapabilities
  { toolListChanged :: Maybe Bool
  } deriving (Show, Eq, Generic)

instance ToJSON ToolCapabilities where
  toJSON caps = object $ catMaybes
    [ fmap ("listChanged" .=) (toolListChanged caps)
    ]

-- | The @completions@ capability, which has no options.
data CompletionCapabilities = CompletionCapabilities
  { -- No sub-capabilities defined
  } deriving (Show, Eq, Generic)

instance ToJSON CompletionCapabilities where
  toJSON _ = object []

-- | The @logging@ capability, which has no options.
data LoggingCapabilities = LoggingCapabilities
  { -- No specific sub-capabilities for logging yet
  } deriving (Show, Eq, Generic)

instance ToJSON LoggingCapabilities where
  toJSON _ = object []

-- | Server capabilities
data ServerCapabilities = ServerCapabilities
  { capabilityPrompts     :: Maybe PromptCapabilities
  , capabilityResources   :: Maybe ResourceCapabilities
  , capabilityTools       :: Maybe ToolCapabilities
  , capabilityCompletions :: Maybe CompletionCapabilities
  , capabilityLogging     :: Maybe LoggingCapabilities
  } deriving (Show, Eq, Generic)

instance ToJSON ServerCapabilities where
  toJSON caps = object $ catMaybes
    [ fmap ("prompts" .=) (capabilityPrompts caps)
    , fmap ("resources" .=) (capabilityResources caps)
    , fmap ("tools" .=) (capabilityTools caps)
    , fmap ("completions" .=) (capabilityCompletions caps)
    , fmap ("logging" .=) (capabilityLogging caps)
    ]

-- Preserve arbitrary schema vocabularies, including extension keywords.
-- The compact constructors are for authoring, decoding uses raw keywords.
instance FromJSON Schema where
  parseJSON = withObject "Schema" $ \o ->
    Schema <$> o .:? "description" <*> pure (SchemaRaw (KM.delete "description" o))

instance FromJSON ToolAnnotations where
  parseJSON = withObject "ToolAnnotations" $ \o -> ToolAnnotations
    <$> o .:? "title" <*> o .:? "readOnlyHint" <*> o .:? "destructiveHint"
    <*> o .:? "idempotentHint" <*> o .:? "openWorldHint"

instance FromJSON ToolDefinition where
  parseJSON = withObject "ToolDefinition" $ \o -> ToolDefinition
    <$> o .: "name" <*> o .:? "description" .!= "" <*> o .: "inputSchema"
    <*> o .:? "outputSchema" <*> o .:? "title" <*> o .:? "annotations"
    <*> o .:? "icons" .!= []

instance FromJSON PromptMessage where
  parseJSON = withObject "PromptMessage" $ \o -> PromptMessage
    <$> o .: "role" <*> o .: "content"

instance FromJSON ArgumentDefinition where
  parseJSON = withObject "ArgumentDefinition" $ \o -> ArgumentDefinition
    <$> o .: "name" <*> o .:? "description" .!= "" <*> o .:? "required" .!= False

instance FromJSON PromptDefinition where
  parseJSON = withObject "PromptDefinition" $ \o -> PromptDefinition
    <$> o .: "name" <*> o .:? "description" .!= "" <*> o .:? "arguments" .!= []
    <*> o .:? "title" <*> o .:? "icons" .!= []

instance FromJSON ResourceTemplateDefinition where
  parseJSON = withObject "ResourceTemplateDefinition" $ \o -> ResourceTemplateDefinition
    <$> o .: "uriTemplate" <*> o .: "name" <*> o .:? "description"
    <*> o .:? "mimeType" <*> o .:? "title" <*> o .:? "icons" .!= []

instance FromJSON PromptCapabilities where
  parseJSON = withObject "PromptCapabilities" $ \o -> PromptCapabilities <$> o .:? "listChanged"

instance FromJSON ResourceCapabilities where
  parseJSON = withObject "ResourceCapabilities" $ \o -> ResourceCapabilities
    <$> o .:? "subscribe" <*> o .:? "listChanged"

instance FromJSON ToolCapabilities where
  parseJSON = withObject "ToolCapabilities" $ \o -> ToolCapabilities <$> o .:? "listChanged"

instance FromJSON CompletionCapabilities where
  parseJSON = withObject "CompletionCapabilities" $ \_ -> pure CompletionCapabilities

instance FromJSON LoggingCapabilities where
  parseJSON = withObject "LoggingCapabilities" $ \_ -> pure LoggingCapabilities

instance FromJSON ServerCapabilities where
  parseJSON = withObject "ServerCapabilities" $ \o -> ServerCapabilities
    <$> o .:? "prompts" <*> o .:? "resources" <*> o .:? "tools"
    <*> o .:? "completions" <*> o .:? "logging"
