module Purslint.Plugin.React.SQLite where

import Prelude

import Data.Maybe (Maybe)
import Data.Nullable (Nullable)
import Data.Nullable as Nullable
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, delay)
import Effect.Class (liftEffect)
import Foreign (Foreign)

foreign import data Database :: Type
foreign import data Statement :: Type

foreign import openImpl :: String -> Database
foreign import closeImpl :: Database -> Unit
foreign import execImpl :: String -> Database -> Unit
foreign import prepareImpl :: String -> Database -> Statement
foreign import stmtRunImpl :: Array Foreign -> Statement -> Unit
foreign import stmtGetImpl :: Array Foreign -> Statement -> Nullable Foreign
foreign import stmtAllImpl :: Array Foreign -> Statement -> Array Foreign

open :: String -> Aff Database
open path = do
  delay (Milliseconds 0.0)
  pure $ openImpl path

close :: Database -> Aff Unit
close db = pure $ closeImpl db

exec :: String -> Database -> Aff Unit
exec sql db = do
  delay (Milliseconds 0.0)
  pure $ execImpl sql db

prepare :: String -> Database -> Aff Statement
prepare sql db = do
  delay (Milliseconds 0.0)
  pure $ prepareImpl sql db

stmtRun :: Array Foreign -> Statement -> Aff Unit
stmtRun params stmt = do
  delay (Milliseconds 0.0)
  pure $ stmtRunImpl params stmt

stmtGet :: Array Foreign -> Statement -> Aff (Maybe Foreign)
stmtGet params stmt = do
  delay (Milliseconds 0.0)
  pure $ Nullable.toMaybe $ stmtGetImpl params stmt

stmtAll :: Array Foreign -> Statement -> Aff (Array Foreign)
stmtAll params stmt = do
  delay (Milliseconds 0.0)
  pure $ stmtAllImpl params stmt
