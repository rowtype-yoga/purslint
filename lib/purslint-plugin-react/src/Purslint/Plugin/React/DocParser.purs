module Purslint.Plugin.React.DocParser
  ( Documentation
  , extractDocumentation
  , formatAsMarkdown
  ) where

import Prelude
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..))
import Data.String as String
import Effect (Effect)
import Effect.Exception (catchException)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)

type Documentation =
  { documentation :: String
  , examples :: Array String
  }

-- | Extract documentation comments from a PureScript source file
extractDocumentation :: String -> Int -> Int -> Effect Documentation
extractDocumentation filePath startLine _endLine = do
  content <- catchException (\_ -> pure "") $ readTextFile UTF8 filePath
  if String.null content then pure { documentation: "", examples: [] }
  else pure $ parseDocumentation content startLine

-- | Parse documentation from file content
parseDocumentation :: String -> Int -> Documentation
parseDocumentation content startLine = do
  let lines = String.split (Pattern "\n") content
  let idx = findDeclarationStart lines (startLine - 1)
  collectDocComments lines idx

-- | Find the start of the declaration (before any doc comments)
findDeclarationStart :: Array String -> Int -> Int
findDeclarationStart lines startIdx = do
  let idx = skipBlanksBackward lines startIdx
  walkBackToDeclaration lines idx
  where
  skipBlanksBackward lns i
    | i < 0 = i
    | otherwise =
        case Array.index lns i of
          Nothing -> i
          Just line ->
            if String.null (String.trim line) then skipBlanksBackward lns (i - 1)
            else i

  walkBackToDeclaration lns i
    | i < 0 = i
    | otherwise =
        case Array.index lns i of
          Nothing -> i
          Just line -> do
            let trimmed = String.trim line
            if String.null trimmed then walkBackToDeclaration lns (i - 1)
            else if String.take 2 trimmed == "--" then i -- Found comment, stop here
            else do
              let startsDeclaration = not (String.take 1 line == " " || String.take 1 line == "\t")
              if startsDeclaration && i > 0 then checkPreviousLine lns i
              else walkBackToDeclaration lns (i - 1)

  checkPreviousLine lns i = do
    let checkIdx = skipBlanksBackward lns (i - 1)
    case Array.index lns checkIdx of
      Nothing -> i - 1
      Just prevLine -> do
        let trimmed = String.trim prevLine
        if String.take 2 trimmed == "--" then i - 1 -- Found comments before declaration
        else walkBackToDeclaration lns (i - 1)

-- | Collect doc comments walking backwards from a position
collectDocComments :: Array String -> Int -> Documentation
collectDocComments lines startIdx = go startIdx { docLines: [], examples: [], inExample: false, currentExample: [] }
  where
  go idx state
    | idx < 0 = finalize state
    | otherwise =
        case Array.index lines idx of
          Nothing -> finalize state
          Just line -> do
            let trimmed = String.trim line
            if String.take 4 trimmed == "-- |" then do
              let content = String.trim $ String.drop 4 trimmed
              handleDocLine content idx state
            else if String.take 2 trimmed == "--" then go (idx - 1) state -- Skip regular comments
            else if String.null trimmed then go (idx - 1) state -- Skip blank lines
            else finalize state -- Non-comment, stop

  handleDocLine content idx state =
    if String.take 3 content == "```" then handleCodeFence idx state
    else if state.inExample then go (idx - 1) state { currentExample = Array.cons content state.currentExample }
    else go (idx - 1) state { docLines = Array.cons content state.docLines }

  handleCodeFence idx state =
    if state.inExample then do
      -- End of code block (walking backwards, so this is start marker)
      let newExamples = Array.cons (String.joinWith "\n" state.currentExample) state.examples
      go (idx - 1) state { examples = newExamples, currentExample = [], inExample = false }
    else
      go (idx - 1) state { inExample = true }

  finalize state =
    { documentation: String.trim $ String.joinWith "\n" state.docLines
    , examples: state.examples
    }

-- | Format documentation as Markdown for LSP
formatAsMarkdown :: Documentation -> String
formatAsMarkdown doc = do
  let parts = []

  -- Add main documentation if present
  let
    parts' =
      if String.null doc.documentation then parts
      else Array.snoc parts doc.documentation

  -- Add examples if present
  let
    parts'' =
      if Array.null doc.examples then parts'
      else do
        let exampleHeader = "**Examples:**"
        let formattedExamples = map formatExampleMarkdown doc.examples
        Array.concat [ parts', [ exampleHeader ], formattedExamples ]

  String.joinWith "\n\n" parts''

formatExampleMarkdown :: String -> String
formatExampleMarkdown code =
  "```purescript\n" <> code <> "\n```"
