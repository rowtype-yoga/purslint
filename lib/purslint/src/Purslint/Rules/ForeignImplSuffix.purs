module Purslint.Rules.ForeignImplSuffix where

import Prelude

import Data.String as String
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), notice)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Declaration(..), Foreign(..), Ident(..), Labeled(..), Name(..))

-- | Elements of PureScript Style #58: a foreign import ends in `Impl` and stays behind a
-- | PureScript wrapper, so the JavaScript shape never leaks into callers.
foreignImplSuffixRule :: Rule
foreignImplSuffixRule = mkVisitorRule (RuleId "ForeignImplSuffix") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onDecl = checkDecl }

  checkDecl :: Declaration Void -> Array LintWarning
  checkDecl decl = case decl of
    DeclForeign _ _ (ForeignValue (Labeled { label: Name { name: Ident name } }))
      | not (String.contains (String.Pattern "Impl") name) ->
          [ notice "ForeignImplSuffix" Hint ("Name the foreign import " <> name <> "Impl and wrap it in a PureScript " <> name) (rangeOf decl) ]
    _ -> []
