module Test.LSP.Client
  ( LSPClient
  , startLSP
  , stopLSP
  , request
  , notify
  ) where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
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
import Node.Encoding (Encoding(..))
import Node.EventEmitter (on)
import Node.Library.Execa (execa)
import Node.Stream (dataHStr)
import Node.Stream as Stream
import Unsafe.Coerce (unsafeCoerce)

type LSPClient =
  { requestId :: Ref Int
  , resolvers :: Ref (Array { id :: Int, resolve :: Foreign -> Effect Unit })
  , writeMsg :: String -> Effect Unit
  , kill :: Aff Unit
  }

startLSP :: String -> Aff LSPClient
startLSP lspPath = do
  spawned <- execa "node" [ lspPath, "--stdio" ] identity
  requestId <- liftEffect $ Ref.new 0
  resolvers <- liftEffect $ Ref.new []
  let
    writeMsg msg = do
      let header = "Content-Length: " <> show (byteLength msg) <> "\r\n\r\n"
      case spawned.stdin of
        Nothing -> Console.error "LSP stdin not available"
        Just s -> void $ Stream.writeString s.stream UTF8 (header <> msg)
  case spawned.stdout of
    Nothing -> pure unit
    Just s -> liftEffect do
      Stream.setEncoding s.stream UTF8
      void $ on dataHStr (onData resolvers) s.stream
  pure { requestId, resolvers, writeMsg, kill: void $ spawned.killForced (Milliseconds 5000.0) }

onData :: Ref (Array { id :: Int, resolve :: Foreign -> Effect Unit }) -> String -> Effect Unit
onData resolversRef chunk = do
  appendBuffer chunk
  drainMessages resolversRef

drainMessages :: Ref (Array { id :: Int, resolve :: Foreign -> Effect Unit }) -> Effect Unit
drainMessages resolversRef = do
  mBody <- tryParseBuffer
  case mBody of
    Nothing -> pure unit
    Just body -> do
      let parsed = jsonParse body
      case getFieldInt "id" parsed of
        Nothing -> drainMessages resolversRef
        Just msgId -> do
          rs <- Ref.read resolversRef
          case Array.findIndex (\r -> r.id == msgId) rs of
            Nothing -> drainMessages resolversRef
            Just idx -> case Array.index rs idx of
              Nothing -> drainMessages resolversRef
              Just r -> do
                Ref.write (fromMaybe rs (Array.deleteAt idx rs)) resolversRef
                r.resolve parsed
                drainMessages resolversRef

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

-- FFI

foreign import jsonParse :: String -> Foreign
foreign import jsonStringify :: Foreign -> String
foreign import hasKeyImpl :: String -> Foreign -> Boolean
foreign import getKeyImpl :: String -> Foreign -> Foreign
foreign import appendBuffer :: String -> Effect Unit
foreign import tryParseBufferImpl :: Effect (Nullable String)
foreign import byteLength :: String -> Int

tryParseBuffer :: Effect (Maybe String)
tryParseBuffer = toMaybe <$> tryParseBufferImpl

getFieldInt :: String -> Foreign -> Maybe Int
getFieldInt key obj =
  if hasKeyImpl key obj then Just (unsafeCoerce (getKeyImpl key obj))
  else Nothing
