module LSP.Stdio where

import Prelude
import Data.Either (Either(..))
import Data.Maybe (Maybe)
import Effect (Effect)
import Effect.Aff (Aff, makeAff, Canceler(..))
import Effect.Class (liftEffect)
import Foreign (Foreign)

-- | Subscribe to the next message with a callback, returns cancel token
foreign import subscribeMessageImpl :: (Maybe String -> Effect Unit) -> Effect (Effect Unit)

-- | Read a JSON-RPC message from stdin in Aff
readMessage :: Aff (Maybe String)
readMessage = makeAff \cb -> do
  cancelToken <- subscribeMessageImpl \msg -> cb (Right msg)
  pure $ Canceler \_ -> liftEffect cancelToken

-- | Write a JSON-RPC message to stdout
foreign import writeMessage :: String -> Effect Unit

-- | Log a message to stderr (for debugging)
foreign import logMessage :: String -> Effect Unit

-- | Parse JSON string to Foreign
foreign import parseJSON :: String -> Maybe Foreign

-- | Stringify Foreign to JSON
foreign import stringifyJSON :: Foreign -> String

