module Main.Go where

import Prelude

import Data.Array as Array
import Data.Either (Either, either)
import Data.Newtype (un)
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Exception (throw)
import Data.Foldable (sum)
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Go.FilePath (FilePath(..))
import Go.IO (getNumCapabilities, toAff)
import Go.IO.Async (mapConcurrently)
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

  -- One goroutine per processor, each checking every n-th file in turn: a goroutine per
  -- file would hold every file's work in memory at once. Results come back in file order.
  concurrently :: forall a b. (a -> Effect b) -> Array a -> Aff (Array b)
  concurrently check files = toAff do
    workers <- getNumCapabilities
    results <- mapConcurrently (traverse (IO.IO <<< check)) (dealt workers files)
    pure (collected results)

  dealt :: forall a. Int -> Array a -> Array (Array a)
  dealt workers items = Array.range 0 (max 1 workers - 1) # map \worker ->
    Array.mapMaybe identity (Array.mapWithIndex (\index item -> if index `mod` max 1 workers == worker then Just item else Nothing) items)

  collected :: forall b. Array (Array b) -> Array b
  collected shares = Array.range 0 (sum (map Array.length shares) - 1) # Array.mapMaybe \index ->
    Array.index shares (index `mod` Array.length shares) >>= \share -> Array.index share (index / Array.length shares)

  isDirectory path = either (const false) OS.isDir <$> OS.stat (FilePath path)

  orThrow :: forall a. Either FSError a -> Effect a
  orThrow = either (throw <<< show) pure
