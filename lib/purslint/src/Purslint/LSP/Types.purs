module Purslint.LSP.Types where

import Prelude
import Data.Maybe (Maybe)
import Data.Void (Void)
import PureScript.CST.Types (Module)

type Position = { line :: Int, column :: Int }
type Range = { start :: Position, end :: Position }

data CompletionItemKind = CompletionField | CompletionFunction | CompletionVariable | CompletionKeyword
derive instance eqCompletionItemKind :: Eq CompletionItemKind

type CompletionItem = { label :: String, kind :: CompletionItemKind, detail :: Maybe String, documentation :: Maybe String, insertText :: Maybe String }
type HoverInfo = { contents :: String, range :: Maybe Range }

data CodeActionKind = QuickFix | Refactor | Source
derive instance eqCodeActionKind :: Eq CodeActionKind

type TextEdit = { range :: Range, newText :: String }
type WorkspaceEdit = { changes :: Array TextEdit }
type CodeAction = { title :: String, kind :: CodeActionKind, edit :: WorkspaceEdit }

type CompletionProvider = { triggerCharacters :: Array String, provide :: Module Void -> Position -> Array CompletionItem }
type HoverProvider = { provide :: Module Void -> Position -> Maybe HoverInfo }
type CodeActionProvider = { provide :: Module Void -> Range -> Array CodeAction }
