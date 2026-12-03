-- | What UseWhen and UseUnless share: recognising `pure unit`, and writing
-- | `when cond action` so that it parses and keeps the action's layout.
module Purslint.WhenUnless
  ( isPureUnit
  , applied
  ) where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Foldable (foldMap)
import Data.Maybe (Maybe(..))
import Data.Monoid (power)
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Layout (printNodeAt)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..), Wrapped(..))

-- | `pure unit` (or `return unit`), and nothing else.
isPureUnit :: ImportInfo -> Expr Void -> Boolean
isPureUnit imports = case _ of
  ExprApp function arguments | [ AppTerm argument ] <- NEA.toArray arguments -> isPure function && isUnit argument
  ExprParens (Wrapped { value }) -> isPureUnit imports value
  _ -> false
  where
  isPure = case _ of
    ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> (name == "pure" || name == "return") && hasValue imports name
    _ -> false
  isUnit = case _ of
    ExprIdent (QualifiedName { name: Ident "unit" }) -> true
    ExprParens (Wrapped { value }) -> isUnit value
    _ -> false

-- | `function cond action`, written where the `if` at the given expression stood. Nothing
-- | when the condition spans lines.
applied :: String -> Expr Void -> Expr Void -> Expr Void -> Maybe String
applied function ifExpr cond action =
  if singleLine cond then Just (function <> " " <> argument cond <> " " <> lastArgument)
  else Nothing
  where
  column = (rangeOf ifExpr).start.column

  lastArgument = case action of
    ExprDo { statements } | not (singleLine action) ->
      "do" <> foldMap (\statement -> "\n" <> power " " (column + 2) <> printNodeAt (column + 2) statement) (NEA.toArray statements)
    _ | singleLine action -> argument action
    _ -> "(" <> printNodeAt (column + 2) action <> ")"

  argument expr = if atomic expr then printNodeAt 0 expr else "(" <> printNodeAt 0 expr <> ")"

  atomic = case _ of
    ExprIdent _ -> true
    ExprConstructor _ -> true
    ExprBoolean _ _ -> true
    ExprInt _ _ -> true
    ExprNumber _ _ -> true
    ExprString _ _ -> true
    ExprChar _ _ -> true
    ExprArray _ -> true
    ExprRecord _ -> true
    ExprParens _ -> true
    ExprRecordAccessor _ -> true
    _ -> false

  singleLine expr = (rangeOf expr).start.line == (rangeOf expr).end.line
