module Purslint.Plugin.React.FileStats
  ( getFileMtime
  , fileExists
  ) where

import Effect (Effect)

foreign import getFileMtimeImpl :: String -> Effect Int
foreign import fileExistsImpl :: String -> Effect Boolean

getFileMtime :: String -> Effect Int
getFileMtime = getFileMtimeImpl

fileExists :: String -> Effect Boolean
fileExists = fileExistsImpl
