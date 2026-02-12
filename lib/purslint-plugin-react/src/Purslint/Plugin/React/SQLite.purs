module Purslint.Plugin.React.SQLite
  ( Database
  , Statement
  , openDatabase
  , closeDatabase
  , execSync
  , querySync
  , prepareStatement
  , runStatement
  , queryStatement
  , ensureDatabaseDir
  ) where

import Prelude
import Effect (Effect)
import Foreign (Foreign)

foreign import data Database :: Type
foreign import data Statement :: Type

foreign import openDatabaseImpl :: String -> Effect Database
foreign import closeDatabaseImpl :: Database -> Effect Unit
foreign import execSyncImpl :: Database -> String -> Effect Unit
foreign import querySyncImpl :: Database -> String -> Effect (Array Foreign)
foreign import prepareStatementImpl :: Database -> String -> Effect Statement
foreign import runStatementImpl :: Statement -> Array Foreign -> Effect Unit
foreign import queryStatementImpl :: Statement -> Array Foreign -> Effect (Array Foreign)
foreign import ensureDatabaseDirImpl :: Effect String

openDatabase :: String -> Effect Database
openDatabase = openDatabaseImpl

closeDatabase :: Database -> Effect Unit
closeDatabase = closeDatabaseImpl

execSync :: Database -> String -> Effect Unit
execSync = execSyncImpl

querySync :: Database -> String -> Effect (Array Foreign)
querySync = querySyncImpl

prepareStatement :: Database -> String -> Effect Statement
prepareStatement = prepareStatementImpl

runStatement :: Statement -> Array Foreign -> Effect Unit
runStatement = runStatementImpl

queryStatement :: Statement -> Array Foreign -> Effect (Array Foreign)
queryStatement = queryStatementImpl

ensureDatabaseDir :: Effect String
ensureDatabaseDir = ensureDatabaseDirImpl
