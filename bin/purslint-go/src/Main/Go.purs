module Main.Go where

import Prelude

import Data.Array as Array
import Data.Either (Either, either)
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Data.Newtype (un)
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Exception (throw)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Go.FilePath (FilePath(..))
import Go.IO (getNumCapabilities, toAff)
import Go.IO.Async (pooledMapConcurrentlyN)
import Go.IO.IORef (atomicModifyIORef, newIORef)
import Go.IO.Internal as IO
import Main.Progress as Progress
import Go.OS (Arg(..), ExitCode(..), FSError)
import Go.OS as OS
import Purslint.App as App

main :: Effect Unit
main = do
  latest <- Ref.new Nothing
  launchAff_ (App.run (platform latest))

-- | The Go side of purslint. `latest` keeps the progress of the last run of checks, so the
-- | output can close with its full bar.
platform :: Ref (Maybe Progress.Progress) -> App.Platform
platform latest =
  { arguments
  , exit: OS.exit <<< ExitCode
  , fileExists: OS.exists <<< FilePath
  , readTextFile
  , writeTextFile
  , listDirectory
  , isDirectory
  , concurrently
  , conclude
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
  -- A run that takes longer than 200 ms shows its progress in the terminal.
  concurrently :: (String -> Effect App.FileReport) -> Array String -> Aff (Array App.FileReport)
  concurrently check files = toAff do
    checked <- newIORef { files: 0, warnings: 0 }
    progress <- Progress.start (Array.length files) checked
    IO.IO (Ref.write (Just progress) latest)
    -- With a progress line, one core stays free to draw it smoothly. Past 8 workers the
    -- parsers' allocations wait on each other for Go's heap: 18 workers lint in 1.54 s with
    -- 12.4 s of CPU and 265 MB, 8 workers in 1.26 s with 8.0 s and 192 MB.
    cores <- getNumCapabilities
    showing <- Progress.inTerminal
    let workers = min 8 (if showing then max 1 (cores - 1) else cores)
    results <- pooledMapConcurrentlyN workers (IO.IO <<< check >=> counted checked) files
    Progress.stop progress
    pure results

  counted checked report = do
    atomicModifyIORef checked (\so -> { files: so.files + 1, warnings: so.warnings + report.warnings } /\ unit)
    pure report

  conclude label = Ref.read latest >>= case _ of
    Just progress -> Progress.conclude progress label
    Nothing -> pure false

  isDirectory path = either (const false) OS.isDir <$> OS.stat (FilePath path)

  orThrow :: forall a. Either FSError a -> Effect a
  orThrow = either (throw <<< show) pure
