module Test.LSP.Client
  ( LSPClient
  , startLSP
  , stopLSP
  , request
  , notify
  , waitForNotification
  , waitForDiagnostics
  ) where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (Nullable, toMaybe)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, makeAff, Canceler(..), delay, forkAff, joinFiber, killFiber)
import Effect.Exception as Exception
import Effect.Class (liftEffect)
import Effect.Console as Console
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign (Foreign)
import Node.Encoding (Encoding(..), byteLength)
import Node.EventEmitter (on)
import Node.Library.Execa (execa)
import Node.Stream (dataHStr)
import Node.Stream as Stream
import Unsafe.Coerce (unsafeCoerce)

type LSPClient =
  { requestId :: Ref Int
  , resolvers :: Ref (Array { id :: Int, resolve :: Foreign -> Effect Unit })
  , notifications :: Ref (Array Foreign)
  , writeMsg :: String -> Effect Unit
  , kill :: Aff Unit
  }

startLSP :: String -> Aff LSPClient
startLSP lspPath = do
  spawned <- execa "node" [ lspPath, "--stdio" ] identity
  requestId <- liftEffect $ Ref.new 0
  resolvers <- liftEffect $ Ref.new []
  notifications <- liftEffect $ Ref.new []
  let
    writeMsg msg = do
      let header = "Content-Length: " <> show (byteLength msg UTF8) <> "\r\n\r\n"
      case spawned.stdin of
        Nothing -> Console.error "LSP stdin not available"
        Just s -> void $ Stream.writeString s.stream UTF8 (header <> msg)
  case spawned.stdout of
    Nothing -> pure unit
    Just s -> liftEffect do
      Stream.setEncoding s.stream UTF8
      void $ on dataHStr (onData resolvers notifications) s.stream
  pure { requestId, resolvers, notifications, writeMsg, kill: void $ spawned.killForced (Milliseconds 5000.0) }

onData :: Ref (Array { id :: Int, resolve :: Foreign -> Effect Unit }) -> Ref (Array Foreign) -> String -> Effect Unit
onData resolversRef notificationsRef chunk = do
  appendBuffer chunk
  drainMessages resolversRef notificationsRef

drainMessages :: Ref (Array { id :: Int, resolve :: Foreign -> Effect Unit }) -> Ref (Array Foreign) -> Effect Unit
drainMessages resolversRef notificationsRef = do
  mBody <- tryParseBuffer
  case mBody of
    Nothing -> pure unit
    Just body -> do
      let parsed = jsonParse body
      case getFieldInt "id" parsed of
        Nothing -> do
          Ref.modify_ (_ <> [ parsed ]) notificationsRef
          drainMessages resolversRef notificationsRef
        Just msgId -> do
          rs <- Ref.read resolversRef
          case Array.findIndex (\r -> r.id == msgId) rs of
            Nothing -> drainMessages resolversRef notificationsRef
            Just idx -> case Array.index rs idx of
              Nothing -> drainMessages resolversRef notificationsRef
              Just r -> do
                Ref.write (fromMaybe rs (Array.deleteAt idx rs)) resolversRef
                r.resolve parsed
                drainMessages resolversRef notificationsRef

request :: LSPClient -> String -> Foreign -> Aff Foreign
request client method params = do
  id <- liftEffect do
    Ref.modify_ (_ + 1) client.requestId
    Ref.read client.requestId
  fiber <- forkAff $ makeAff \cb -> do
    Ref.modify_ (_ <> [ { id, resolve: \resp -> cb (Right resp) } ]) client.resolvers
    client.writeMsg $ jsonStringify $ unsafeCoerce { jsonrpc: "2.0", id, method, params }
    pure $ Canceler \_ -> pure unit
  timer <- forkAff do
    delay (Milliseconds 10000.0)
    killFiber (Exception.error $ "Request timed out: " <> method) fiber
  result <- joinFiber fiber
  killFiber (Exception.error "done") timer
  pure result

notify :: LSPClient -> String -> Foreign -> Aff Unit
notify client method params = liftEffect
  $ client.writeMsg
  $ jsonStringify
  $ unsafeCoerce { jsonrpc: "2.0", method, params }

stopLSP :: LSPClient -> Aff Unit
stopLSP client = do
  notify client "exit" (unsafeCoerce {})
  delay (Milliseconds 200.0)
  client.kill

waitForNotification :: LSPClient -> String -> Aff (Maybe Foreign)
waitForNotification client method = waitForNotificationWhere client method (const true)

-- | The next diagnostics the server publishes for this document: earlier tests leave the
-- | diagnostics of their own documents in the queue.
waitForDiagnostics :: LSPClient -> String -> Aff (Maybe Foreign)
waitForDiagnostics client uri = waitForNotificationWhere client "textDocument/publishDiagnostics" \params ->
  getFieldStr "uri" params == Just uri

waitForNotificationWhere :: LSPClient -> String -> (Foreign -> Boolean) -> Aff (Maybe Foreign)
waitForNotificationWhere client method wanted = poll 30
  where
  poll n = do
    result <- liftEffect do
      queue <- Ref.read client.notifications
      let idx = Array.findIndex (\msg -> getFieldStr "method" msg == Just method && maybe false wanted (getFieldObj "params" msg)) queue
      case idx of
        Nothing -> pure Nothing
        Just i -> case Array.index queue i of
          Nothing -> pure Nothing
          Just msg -> do
            Ref.write (fromMaybe queue (Array.deleteAt i queue)) client.notifications
            pure $ getFieldObj "params" msg
    case result of
      Just msg -> pure (Just msg)
      Nothing | n <= 0 -> pure Nothing
      Nothing -> do
        delay (Milliseconds 100.0)
        poll (n - 1)

getFieldStr :: String -> Foreign -> Maybe String
getFieldStr key obj =
  if hasKeyImpl key obj then Just (unsafeCoerce (getKeyImpl key obj))
  else Nothing

getFieldObj :: String -> Foreign -> Maybe Foreign
getFieldObj key obj =
  if hasKeyImpl key obj then Just (getKeyImpl key obj)
  else Nothing

-- FFI

foreign import jsonParse :: String -> Foreign
foreign import jsonStringify :: Foreign -> String
foreign import hasKeyImpl :: String -> Foreign -> Boolean
foreign import getKeyImpl :: String -> Foreign -> Foreign
foreign import appendBuffer :: String -> Effect Unit
foreign import tryParseBufferImpl :: Effect (Nullable String)

tryParseBuffer :: Effect (Maybe String)
tryParseBuffer = toMaybe <$> tryParseBufferImpl

getFieldInt :: String -> Foreign -> Maybe Int
getFieldInt key obj =
  if hasKeyImpl key obj then Just (unsafeCoerce (getKeyImpl key obj))
  else Nothing
