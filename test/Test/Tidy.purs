-- | Formatting code with purs-tidy, for tests that check a fix comes out tidy.
module Test.Tidy where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String as String
import Effect (Effect)
import Go.OS (Arg(..), ExitCode(..))
import Go.OS.Exec (Program(..), Stdin(..), command, run)

formatModule :: String -> Effect String
formatModule str = do
  result <- runTidy str
  pure case result of
    Left _ -> str
    Right r -> r.stdout

formatExpr :: String -> Effect String
formatExpr str = do
  let moduleCode = "module T where\nx = " <> str <> "\n"
  result <- runTidy moduleCode
  pure case result of
    Left _ -> str
    Right r -> extractExpr r.stdout
  where
  extractExpr output = do
    let lines = String.split (String.Pattern "\n") output
    case Array.findIndex (\l -> String.take 4 l == "x = ") lines of
      Nothing -> str
      Just idx -> do
        let first = String.drop 4 (unsafeIndex lines idx)
        let rest = Array.takeWhile (\l -> l == "" || String.take 1 l == " ") (Array.drop (idx + 1) lines)
        let trimmed = dropTrailingEmpty (Array.cons first rest)
        String.joinWith "\n" trimmed

  dropTrailingEmpty arr = case Array.last arr of
    Just "" -> dropTrailingEmpty (Array.dropEnd 1 arr)
    _ -> arr

  unsafeIndex arr i = case Array.index arr i of
    Just x -> x
    Nothing -> ""

-- | The code as purs-tidy formats it, or nothing when purs-tidy fails or isn't installed.
runTidy :: String -> Effect (Either String { stdout :: String })
runTidy input = do
  result <- run ((command (Program "purs-tidy") [ Arg "format" ]) { stdin = Text input })
  pure case result of
    Right output | output.exitCode == ExitCode 0 -> Right { stdout: output.stdout }
    Right output -> Left output.stderr
    Left error -> Left (show error)
