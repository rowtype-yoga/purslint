module Purslint.Tidy where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String as String
import Effect (Effect)
import Effect.Exception as Exception
import Node.Buffer as Buffer
import Node.Encoding (Encoding(..))
import Node.Library.Execa (ExecaResult, execaSync)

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

runTidy :: String -> Effect (Either Exception.Error ExecaResult)
runTidy input = do
  buf <- Buffer.fromString input UTF8
  Exception.try $ execaSync "purs-tidy" [ "format" ] (_ { input = Just buf })
