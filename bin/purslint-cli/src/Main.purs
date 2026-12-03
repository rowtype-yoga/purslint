module Main where

import Prelude

import Data.Array as Array
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Node.CLI as Process
import Node.FS.Simple as FS
import Purslint.App as App

main :: Effect Unit
main = launchAff_ $ App.run
  { arguments: Array.drop 2 <$> Process.argv
  , exit: Process.exit
  , fileExists: FS.exists
  , readTextFile: FS.readTextFile
  , writeTextFile: FS.writeTextFile
  , listDirectory: FS.readdir
  , isDirectory: map _.isDirectory <<< FS.stat
  , concurrently: \check files -> traverse check files # liftEffect
  }
