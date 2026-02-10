module LSP.Stdio where

import Prelude
import Data.Maybe (Maybe)
import Effect (Effect)
import Effect.Aff (Aff)
import Control.Promise (Promise, toAffE)
import Foreign (Foreign)

-- | Read a JSON-RPC message from stdin (returns a Promise)
foreign import readMessageImpl :: Effect (Promise (Maybe String))

-- | Read a JSON-RPC message from stdin in Aff
readMessage :: Aff (Maybe String)
readMessage = toAffE readMessageImpl

-- | Write a JSON-RPC message to stdout
foreign import writeMessage :: String -> Effect Unit

-- | Log a message to stderr (for debugging)
foreign import logMessage :: String -> Effect Unit

-- | Parse JSON string to Foreign
foreign import parseJSON :: String -> Maybe Foreign

-- | Stringify Foreign to JSON
foreign import stringifyJSON :: Foreign -> String
