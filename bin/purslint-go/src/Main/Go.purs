module Main.Go where

import Prelude

import Data.Either (Either, either)
import Data.Newtype (un)
import Effect (Effect)
import Effect.Exception (throw)
import Go.FilePath (FilePath(..))
import Go.OS (Arg(..), ExitCode(..), FSError)
import Go.OS as OS
import Purslint.App as App

main :: Effect Unit
main = App.run
  { arguments
  , exit: OS.exit <<< ExitCode
  , fileExists: OS.exists <<< FilePath
  , readTextFile
  , writeTextFile
  , listDirectory
  , isDirectory
  }
  where
  arguments = map (un Arg) <$> OS.args

  readTextFile path = OS.readFile (FilePath path) >>= orThrow

  writeTextFile path content = OS.writeFile (FilePath path) content >>= orThrow

  listDirectory path = do
    entries <- OS.readDir (FilePath path) >>= orThrow
    pure (un FilePath <<< OS.entryName <$> entries)

  isDirectory path = either (const false) OS.isDir <$> OS.stat (FilePath path)

  orThrow :: forall a. Either FSError a -> Effect a
  orThrow = either (throw <<< show) pure
