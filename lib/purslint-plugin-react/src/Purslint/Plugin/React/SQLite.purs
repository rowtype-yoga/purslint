module Purslint.Plugin.React.SQLite where

import Prelude

import Data.Maybe (Maybe)
import Data.Nullable (Nullable)
import Data.Nullable as Nullable
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, runEffectFn1, runEffectFn2)
import Foreign (Foreign)

foreign import data Database :: Type
foreign import data Statement :: Type

foreign import openImpl :: EffectFn1 String Database
foreign import closeImpl :: EffectFn1 Database Unit
foreign import execImpl :: EffectFn2 String Database Unit
foreign import prepareImpl :: EffectFn2 String Database Statement
foreign import stmtRunImpl :: EffectFn2 (Array Foreign) Statement Unit
foreign import stmtGetImpl :: EffectFn2 (Array Foreign) Statement (Nullable Foreign)
foreign import stmtAllImpl :: EffectFn2 (Array Foreign) Statement (Array Foreign)

open :: String -> Effect Database
open = runEffectFn1 openImpl

close :: Database -> Effect Unit
close = runEffectFn1 closeImpl

exec :: String -> Database -> Effect Unit
exec sql db = runEffectFn2 execImpl sql db

prepare :: String -> Database -> Effect Statement
prepare sql db = runEffectFn2 prepareImpl sql db

stmtRun :: Array Foreign -> Statement -> Effect Unit
stmtRun params stmt = runEffectFn2 stmtRunImpl params stmt

stmtGet :: Array Foreign -> Statement -> Effect (Maybe Foreign)
stmtGet params stmt = runEffectFn2 stmtGetImpl params stmt <#> Nullable.toMaybe

stmtAll :: Array Foreign -> Statement -> Effect (Array Foreign)
stmtAll params stmt = runEffectFn2 stmtAllImpl params stmt
