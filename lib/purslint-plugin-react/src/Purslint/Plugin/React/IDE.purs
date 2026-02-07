module Purslint.Plugin.React.IDE
  ( readPscIdePort
  , queryType
  ) where

import Prelude
import Data.Int (fromString) as Int
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, Error, throwError, error)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)
import Effect.Class (liftEffect)
import Foreign (Foreign, unsafeToForeign)

foreign import readPortFile :: String -> Effect String
foreign import queryPscIde :: Int -> Foreign -> EffectFnAff Foreign

readPscIdePort :: Aff Int
readPscIdePort = do
  portStr <- liftEffect $ readPortFile ".psc-ide-port"
  case Int.fromString portStr of
    Just port -> pure port
    Nothing -> throwError $ error "Invalid port in .psc-ide-port"

queryType :: Int -> String -> Aff Foreign
queryType port identifier = do
  let cmd = { command: "type", params: { search: identifier, filters: [] } }
  fromEffectFnAff $ queryPscIde port (unsafeToForeign cmd)
