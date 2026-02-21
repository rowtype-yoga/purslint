module LSP.Stdio where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String.Regex (Regex, match, regex)
import Data.String.Regex.Flags (noFlags)
import Effect (Effect)
import Effect.Aff (Aff, makeAff, Canceler(..))
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign (Foreign)
import Data.Int as Int
import Node.Buffer.Immutable as IBuffer
import Node.Encoding (Encoding(..), byteLength)
import Node.EventEmitter as EventEmitter
import Node.Process as Process
import Node.Stream as Stream
import Unsafe.Coerce (unsafeCoerce)

type MessageCallback = Maybe String -> Effect Unit

type StdinState =
  { buffer :: IBuffer.ImmutableBuffer
  , queue :: Array String
  , waiting :: Maybe MessageCallback
  }

foreign import writeMessage :: String -> Effect Unit
foreign import logMessage :: String -> Effect Unit
foreign import parseJSON :: String -> Maybe Foreign
foreign import stringifyJSON :: Foreign -> String
foreign import setImmediateImpl :: Effect Unit -> Effect Unit

mkStdinReader :: Effect { readMessage :: Aff (Maybe String) }
mkStdinReader = do
  stateRef <- Ref.new
    { buffer: IBuffer.alloc 0
    , queue: []
    , waiting: Nothing
    }
  Process.stdin # EventEmitter.on_ Stream.dataH \chunk -> do
    let immChunk = unsafeCoerce chunk :: IBuffer.ImmutableBuffer
    Ref.modify_ (\s -> s { buffer = IBuffer.concat [ s.buffer, immChunk ] }) stateRef
    drainBuffer stateRef
  pure { readMessage: readMessageAff stateRef }

readMessageAff :: Ref StdinState -> Aff (Maybe String)
readMessageAff stateRef = makeAff \cb -> do
  state <- Ref.read stateRef
  case Array.uncons state.queue of
    Just { head, tail } -> do
      Ref.modify_ (_ { queue = tail }) stateRef
      setImmediateImpl $ cb (Right (Just head))
    Nothing ->
      Ref.modify_ (_ { waiting = Just \msg -> cb (Right msg) }) stateRef
  pure $ Canceler \_ -> liftEffect do
    Ref.modify_ (_ { waiting = Nothing }) stateRef

drainBuffer :: Ref StdinState -> Effect Unit
drainBuffer stateRef = do
  state <- Ref.read stateRef
  case tryParseMessage state.buffer of
    Nothing -> pure unit
    Just { message, rest } -> do
      case state.waiting of
        Just cb -> do
          Ref.modify_ (_ { buffer = rest, waiting = Nothing }) stateRef
          setImmediateImpl $ cb (Just message)
        Nothing ->
          Ref.modify_ (\s -> s { buffer = rest, queue = Array.snoc s.queue message }) stateRef
      drainBuffer stateRef

tryParseMessage :: IBuffer.ImmutableBuffer -> Maybe { message :: String, rest :: IBuffer.ImmutableBuffer }
tryParseMessage buf = do
  let bufSize = IBuffer.size buf
  if bufSize == 0 then Nothing
  else do
    let headerStr = IBuffer.readString UTF8 0 (min bufSize 256) buf
    matches <- match contentLengthRegex headerStr
    lengthStr <- join $ NEA.index matches 1
    contentLength <- Int.fromString lengthStr
    let headerEndStr = extractUpToHeaderEnd headerStr
    let headerEnd = byteLength headerEndStr UTF8
    if bufSize < headerEnd + contentLength then Nothing
    else do
      let message = IBuffer.readString UTF8 headerEnd (headerEnd + contentLength) buf
      let rest = IBuffer.slice (headerEnd + contentLength) bufSize buf
      pure { message, rest }

contentLengthRegex :: Regex
contentLengthRegex = case regex "Content-Length:\\s*(\\d+)\\r?\\n\\r?\\n" noFlags of
  Right r -> r
  Left _ -> unsafeCoerce unit

extractUpToHeaderEnd :: String -> String
extractUpToHeaderEnd str = case match headerEndRegex str of
  Just matches -> case NEA.head matches of
    Just m -> m
    Nothing -> str
  Nothing -> str
  where
  headerEndRegex = case regex "^[\\s\\S]*?\\r?\\n\\r?\\n" noFlags of
    Right r -> r
    Left _ -> unsafeCoerce unit
