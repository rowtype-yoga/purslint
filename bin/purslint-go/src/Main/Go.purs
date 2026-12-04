module Main.Go where

import Prelude

import Data.Either (Either, either)
import Data.Newtype (un)
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Exception (throw)
import Go.FilePath (FilePath(..))
import Go.IO (toAff)
import Go.IO.Async (pooledMapConcurrently)
import Go.IO.Internal as IO
import Go.OS (Arg(..), ExitCode(..), FSError)
import Go.OS as OS
import Purslint.App as App

main :: Effect Unit
main = launchAff_ $ App.run
  { arguments
  , exit: OS.exit <<< ExitCode
  , fileExists: OS.exists <<< FilePath
  , readTextFile
  , writeTextFile
  , listDirectory
  , isDirectory
  , concurrently
  }
  where
  arguments = map (un Arg) <$> OS.args

  readTextFile path = OS.readFile (FilePath path) >>= orThrow

  writeTextFile path content = OS.writeFile (FilePath path) content >>= orThrow

  listDirectory path = do
    entries <- OS.readDir (FilePath path) >>= orThrow
    pure (un FilePath <<< OS.entryName <$> entries)

  -- At most one goroutine per core, each taking the next file when done: a goroutine per
  -- file would hold every file's work in memory at once. Results come back in file order.
  concurrently :: forall a b. (a -> Effect b) -> Array a -> Aff (Array b)
  concurrently check files = toAff (pooledMapConcurrently (IO.IO <<< check) files)

  isDirectory path = either (const false) OS.isDir <$> OS.stat (FilePath path)

  orThrow :: forall a. Either FSError a -> Effect a
  orThrow = either (throw <<< show) pure
