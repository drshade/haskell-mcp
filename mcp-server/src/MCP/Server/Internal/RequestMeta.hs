{-# LANGUAGE OverloadedStrings #-}

-- | Shared by protocol dispatch and the transport-specific streaming paths.
module MCP.Server.Internal.RequestMeta
  ( metaLookup
  , plainMetaLookup
  , metaProtocolVersion
  , validateRequestMeta
  , unsupportedVersionError
  ) where

import           Data.Aeson (Value(..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import           Data.Text (Text)
import           MCP.Server.JsonRpc (JsonRpcError(..))
import           MCP.Server.Protocol (allVersions, modernVersions)

-- | Look up an @io.modelcontextprotocol/\<key\>@ entry in a request's
-- params @_meta@ object.
metaLookup :: Text -> Maybe Value -> Maybe Value
metaLookup key params = plainMetaLookup ("io.modelcontextprotocol/" <> key) params

-- | Look up an unprefixed key in a request's params @_meta@ object
-- (e.g. @progressToken@, which the spec defines without a prefix).
plainMetaLookup :: Text -> Maybe Value -> Maybe Value
plainMetaLookup key params = do
  Object o <- params
  Object m <- KM.lookup "_meta" o
  KM.lookup (Key.fromText key) m

-- | The protocol revision a request declares in its params @_meta@
-- (modern, 2026-07-28+ clients). 'Nothing' for legacy requests.
metaProtocolVersion :: Maybe Value -> Maybe Text
metaProtocolVersion params = case metaLookup "protocolVersion" params of
  Just (String v) -> Just v
  _               -> Nothing

-- | Check modern metadata before dispatch, including transport-managed
-- subscriptions. The flag indicates a modern HTTP version header. A legacy
-- request can carry unrelated metadata such as a progress token.
validateRequestMeta :: Bool -> Text -> Maybe Value -> Maybe JsonRpcError
validateRequestMeta modernHeader method params =
  case metaLookup "protocolVersion" params of
    Just (String v)
      | v `notElem` modernVersions -> Just (unsupportedVersionError v)
      | Just (Object _) <- metaLookup "clientCapabilities" params -> Nothing
      | otherwise -> invalid "clientCapabilities" "an object"
    Nothing
      -- The legacy handshake negotiates its version in params. A header
      -- alone must not force initialize into the stateless protocol.
      | not modernHeader || method == "initialize"
      , method `notElem` ["server/discover", "subscriptions/listen"]
      , Nothing <- metaLookup "clientCapabilities" params
      , Nothing <- metaLookup "clientInfo" params -> Nothing
    _ -> invalid "protocolVersion" "a string"
  where
    invalid key expected = Just $ JsonRpcError
      { errorCode = -32602
      , errorMessage = "Expected params._meta.io.modelcontextprotocol/" <> key <> " to be " <> expected
      , errorData = Nothing
      }

-- | The @UnsupportedProtocolVersionError@ (-32022) for a declared version
-- this library does not implement, listing what it does.
unsupportedVersionError :: Text -> JsonRpcError
unsupportedVersionError requested = JsonRpcError
  { errorCode = -32022
  , errorMessage = "Unsupported protocol version"
  , errorData = Just $ object
      [ "supported" .= allVersions
      , "requested" .= requested
      ]
  }
