module Purslint.Rules.AbbreviationCasing where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CodeUnits
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), notice)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Declaration(..), Ident(..), Labeled(..), Name(..), Proper(..))

-- | Elements of PureScript Style #171: abbreviations take mixed case once they are longer
-- | than two letters: `HttpServer`, `parseJson`; `IO` and `Id` stay as they are.
abbreviationCasingRule :: Rule
abbreviationCasingRule = mkVisitorRule (RuleId "AbbreviationCasing") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onDecl = checkDecl }

  checkDecl :: Declaration Void -> Array LintWarning
  checkDecl decl = case declaredName decl of
    Just name | hasLongCapitalRun name ->
      [ notice "AbbreviationCasing" Hint ("Write abbreviations in " <> name <> " in mixed case, as in HttpServer") (rangeOf decl) ]
    _ -> []

  declaredName = case _ of
    DeclSignature (Labeled { label: Name { name: Ident name } }) -> Just name
    DeclData { name: Name { name: Proper name } } _ -> Just name
    DeclType { name: Name { name: Proper name } } _ _ -> Just name
    DeclNewtype { name: Name { name: Proper name } } _ _ _ -> Just name
    _ -> Nothing

  hasLongCapitalRun name = go 0 (CodeUnits.toCharArray name)
    where
    go run chars = case Array.uncons chars of
      Nothing -> false
      Just { head, tail }
        | head >= 'A' && head <= 'Z' -> run + 1 >= 3 || go (run + 1) tail
        | otherwise -> go 0 tail
