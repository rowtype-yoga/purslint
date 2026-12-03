module Main where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Node.CLI as Process
import Node.FS.Simple as FS
import Purslint.App as App

main :: Effect Unit
main = App.run
  { arguments: Array.drop 2 <$> Process.argv
  , exit: Process.exit
  , fileExists: FS.exists
  , readTextFile: FS.readTextFile
  , writeTextFile: FS.writeTextFile
  , listDirectory: FS.readdir
  , isDirectory: map _.isDirectory <<< FS.stat
  }
