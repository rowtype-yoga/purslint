module Purslint.Plugin.React.IDE
  ( readPscIdePort
  , watchPscIdePort
  , queryType
  , queryTypeInModule
  , queryComplete
  , extractPscIdeResult
  ) where

import Prelude
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, throwError, error)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)
import Effect.Class (liftEffect)
import Foreign (Foreign, unsafeToForeign)
import Unsafe.Coerce (unsafeCoerce)

foreign import readPortFile :: String -> Effect String
foreign import watchPortFileImpl :: String -> (String -> Effect Unit) -> Effect (Effect Unit)
foreign import queryPscIde :: Int -> Foreign -> EffectFnAff Foreign

readPscIdePort :: Aff Int
readPscIdePort = do
  portStr <- liftEffect $ readPortFile ".psc-ide-port"
  case Int.fromString portStr of
    Just port -> pure port
    Nothing -> throwError $ error "Invalid port in .psc-ide-port"

watchPscIdePort :: (Maybe Int -> Effect Unit) -> Effect (Effect Unit)
watchPscIdePort onChange = watchPortFileImpl ".psc-ide-port" \content ->
  onChange (Int.fromString content)

queryType :: Int -> String -> Aff Foreign
queryType port identifier = do
  let cmd = { command: "type", params: { search: identifier, filters: [] } }
  fromEffectFnAff $ queryPscIde port (unsafeToForeign cmd)

queryTypeInModule :: Int -> String -> String -> Aff Foreign
queryTypeInModule port identifier moduleName = do
  let
    cmd = unsafeToForeign
      { command: "type"
      , params:
          { search: identifier
          , filters:
              [ { filter: "modules"
                , params: { modules: [ moduleName ] }
                }
              ]
          }
      }
  fromEffectFnAff $ queryPscIde port cmd

extractPscIdeResult :: forall a. Foreign -> Array a
extractPscIdeResult response = do
  let r = (unsafeCoerce response) :: { result :: Array a, resultType :: String }
  if r.resultType == "success" then r.result else []

queryComplete :: Int -> String -> Aff Foreign
queryComplete port prefix = do
  let
    cmd = unsafeToForeign
      { command: "complete"
      , params:
          { filters: [] :: Array {}
          , matcher: { matcher: "flex", params: { search: prefix } }
          }
      }
  fromEffectFnAff $ queryPscIde port cmd
