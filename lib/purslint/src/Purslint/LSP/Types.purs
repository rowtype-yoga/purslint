module Purslint.LSP.Types where

import Prelude
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)

type Position = { line :: Int, column :: Int }
type Range = { start :: Position, end :: Position }

data CompletionItemKind = CompletionField | CompletionFunction | CompletionVariable | CompletionKeyword

derive instance Eq CompletionItemKind

type CompletionItem = { label :: String, kind :: CompletionItemKind, detail :: Maybe String, documentation :: Maybe String, insertText :: Maybe String }
type HoverInfo = { contents :: String, range :: Maybe Range }

data CodeActionKind = QuickFix | Refactor | Source

derive instance Eq CodeActionKind

type TextEdit = { range :: Range, newText :: String }
type WorkspaceEdit = { changes :: Array TextEdit }
type CodeAction = { title :: String, kind :: CodeActionKind, edit :: WorkspaceEdit }

type CompletionProvider =
  { triggerCharacters :: Array String
  , provide :: String -> Int -> Int -> Aff (Array CompletionItem)
  }

type HoverProvider = { provide :: String -> Int -> Int -> Aff (Maybe HoverInfo) }
type CodeActionProvider = { provide :: String -> Range -> Aff (Array CodeAction) }

type SignatureHelpProvider =
  { triggerCharacters :: Array String
  , provide :: String -> Int -> Int -> Aff (Maybe SignatureHelp)
  }

type SignatureHelp =
  { signatures :: Array SignatureInformation
  , activeSignature :: Int
  , activeParameter :: Int
  }

type MarkupContent =
  { kind :: String -- "markdown" or "plaintext"
  , value :: String
  }

type SignatureInformation =
  { label :: String
  , documentation :: Maybe MarkupContent
  , parameters :: Array ParameterInformation
  }

type ParameterInformation =
  { label :: String
  , documentation :: Maybe MarkupContent
  }

type SignatureHelpCache a = Maybe { uri :: String, result :: a }

resolveSignatureHelp :: forall a. Maybe a -> Boolean -> String -> SignatureHelpCache a -> Maybe a
resolveSignatureHelp result isRetrigger uri cached = case result of
  Just _ -> result
  Nothing | isRetrigger -> case cached of
    Just c | c.uri == uri -> Just c.result
    _ -> Nothing
  Nothing -> Nothing
