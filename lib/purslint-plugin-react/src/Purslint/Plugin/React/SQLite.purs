module Purslint.Plugin.React.SQLite where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable)
import Data.Nullable as Nullable
import Effect (Effect)
import Effect.Aff (Aff)
import Foreign (Foreign)

foreign import data Database :: Type
foreign import data Statement :: Type

foreign import openImpl :: String -> Effect (Promise Database)
foreign import closeImpl :: Database -> Effect (Promise Unit)
foreign import execImpl :: String -> Database -> Effect (Promise Unit)
foreign import prepareImpl :: String -> Database -> Effect (Promise Statement)
foreign import stmtRunImpl :: Array Foreign -> Statement -> Effect (Promise Unit)
foreign import stmtGetImpl :: Array Foreign -> Statement -> Effect (Promise (Nullable Foreign))
foreign import stmtAllImpl :: Array Foreign -> Statement -> Effect (Promise (Array Foreign))

open :: String -> Aff Database
open path = toAffE (openImpl path)

close :: Database -> Aff Unit
close db = toAffE (closeImpl db)

exec :: String -> Database -> Aff Unit
exec sql db = toAffE (execImpl sql db)

prepare :: String -> Database -> Aff Statement
prepare sql db = toAffE (prepareImpl sql db)

stmtRun :: Array Foreign -> Statement -> Aff Unit
stmtRun params stmt = toAffE (stmtRunImpl params stmt)

stmtGet :: Array Foreign -> Statement -> Aff (Maybe Foreign)
stmtGet params stmt = toAffE (stmtGetImpl params stmt) <#> Nullable.toMaybe

stmtAll :: Array Foreign -> Statement -> Aff (Array Foreign)
stmtAll params stmt = toAffE (stmtAllImpl params stmt)
