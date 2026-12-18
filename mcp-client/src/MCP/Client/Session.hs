{-# LANGUAGE OverloadedStrings #-}
-- | Message transport and multiplexing. A transport exchanges complete
-- JSON messages. Its owner is responsible for closing the connection.
module MCP.Client.Session
  ( Transport(..), Session, ClientError(..), withSession, request, notify
  , nextNotification, withTimeout
  ) where

import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (forever, void, when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import MCP.Protocol.JsonRpc
import System.Timeout (timeout)

data Transport = Transport
  { receiveMessage :: IO (Maybe Value) -- ^ Nothing on EOF
  , sendMessage :: Value -> IO ()
  }

data ClientError
  = SessionClosed
  | TransportError String
  | InvalidMessage String
  | RemoteError JsonRpcError
  | RequestTimeout Text
  | UnsupportedVersion Text
  | InputRequired Value
  | RepeatedCursor Text
  deriving (Show, Eq)

instance Exception ClientError

data Session = Session
  { pending :: TVar (Map.Map Int (TMVar (Either ClientError Value)))
  , counter :: TVar Int
  , closed :: TMVar ClientError
  , outbound :: TQueue Value
  , notifications :: TBQueue JsonRpcNotification
  , timeoutMicros :: Int
  }

-- | Use a single reader and writer so independent callers can share a session.
-- Failure of either side wakes every waiting caller, including future calls.
withSession :: Transport -> Int -> (Session -> IO a) -> IO a
withSession transport micros use = do
  s <- atomically $ Session <$> newTVar Map.empty <*> newTVar 1 <*> newEmptyTMVar
                          <*> newTQueue <*> newTBQueue 256 <*> pure micros
  let close err = atomically $ void (tryPutTMVar (closed s) err)
      worker action = forever action
        `catches` [ Handler close
                  , Handler (\(e :: IOException) -> close (TransportError (displayException e))) ]
        `finally` close SessionClosed
      readOne = receiveMessage transport >>= maybe (throwIO SessionClosed) (dispatch s)
      writeOne = atomically (readTQueue (outbound s)) >>= sendMessage transport
  withAsync (worker readOne) $ \_ ->
    withAsync (worker writeOne) $ \_ -> use s

ensureOpen :: Session -> STM ()
ensureOpen s = tryReadTMVar (closed s) >>= maybe (pure ()) throwSTM

dispatch :: Session -> Value -> IO ()
dispatch s value = case parseJsonRpcMessage value of
  Left err -> throwIO (InvalidMessage err)
  Right msg -> atomically $ case msg of
    JsonRpcMessageResponse (JsonRpcResponse "2.0" (RequestIdNumber i) result err) -> do
      reply <- case (result, err) of
        (Just v, Nothing) -> pure (Right v)
        (Nothing, Just e) -> pure (Left (RemoteError e))
        _ -> throwSTM (InvalidMessage "Expected exactly one of result and error")
      requests <- readTVar (pending s)
      -- Late replies to cancelled requests are harmless.
      case Map.lookup i requests of
        Nothing -> pure ()
        Just waiter -> do
          putTMVar waiter reply
          writeTVar (pending s) (Map.delete i requests)
    JsonRpcMessageResponse (JsonRpcResponse "2.0" RequestIdNull Nothing (Just err)) ->
      throwSTM (RemoteError err)
    JsonRpcMessageResponse (JsonRpcResponse "2.0" (RequestIdText _) _ _) -> pure ()
    JsonRpcMessageRequest (JsonRpcRequest "2.0" i method _) | i /= RequestIdNull ->
      writeTQueue (outbound s) $ toJSON $
        if method == "ping" then makeSuccessResponse i (object [])
        else makeErrorResponse i (JsonRpcError (-32601) "Method not supported" Nothing)
    JsonRpcMessageNotification n | notificationJsonrpc n == "2.0" -> do
      let queue = notifications s
      full <- isFullTBQueue queue
      when full (void (readTBQueue queue))
      writeTBQueue queue n
    _ -> throwSTM (InvalidMessage "Invalid JSON-RPC version or id")

-- | Read the oldest queued notification. The newest 256 are retained.
nextNotification :: Session -> IO JsonRpcNotification
nextNotification s = atomically $
  readTBQueue (notifications s) `orElse` (readTMVar (closed s) >>= throwSTM)

notify :: ToJSON a => Session -> Text -> a -> IO ()
notify s method params = atomically $ do
  ensureOpen s
  writeTQueue (outbound s) (toJSON (makeNotification method (Just (toJSON params))))

-- Share the queues and request counter while changing just one deadline.
withTimeout :: Int -> Session -> Session
withTimeout micros s = s { timeoutMicros = micros }

request :: (ToJSON a, FromJSON b) => Session -> Text -> a -> IO b
request s method params = mask $ \restore -> do
  (i, waiter) <- atomically $ do
    ensureOpen s
    i <- readTVar (counter s)
    writeTVar (counter s) (i+1)
    waiter <- newEmptyTMVar
    modifyTVar' (pending s) (Map.insert i waiter)
    writeTQueue (outbound s) $ toJSON $
      JsonRpcRequest "2.0" (RequestIdNumber i) method (Just (toJSON params))
    pure (i, waiter)
  let abandon = atomically $ do
        waiting <- Map.member i <$> readTVar (pending s)
        modifyTVar' (pending s) (Map.delete i)
        when (waiting && method /= "initialize") $
          writeTQueue (outbound s) $ toJSON $ makeNotification "notifications/cancelled"
            (Just (object ["requestId" .= i]))
      wait = atomically $ takeTMVar waiter `orElse` (readTMVar (closed s) >>= throwSTM)
  outcome <- restore (timeout (timeoutMicros s) wait) `onException` abandon
  case outcome of
    Nothing -> abandon >> throwIO (RequestTimeout method)
    Just (Left e) -> throwIO e
    Just (Right v@(Object o)) | KM.lookup "resultType" o == Just (String "input_required") ->
      throwIO (InputRequired v)
    Just (Right v) -> case fromJSON v of
      Error why -> throwIO (InvalidMessage why)
      Success result -> pure result
