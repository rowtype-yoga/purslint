module Purslint.Rules.CurriedForeignImport where

import Prelude
import Prim hiding (Type)

import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), notice)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Declaration(..), Foreign(..), Labeled(..), Type(..), Wrapped(..))

-- | Elements of PureScript Style #54: a foreign function of several arguments is cheaper
-- | and clearer as an uncurried `Fn2`, `EffectFn2`, … than as curried JavaScript.
curriedForeignImportRule :: Rule
curriedForeignImportRule = mkVisitorRule (RuleId "CurriedForeignImport") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onDecl = checkDecl }

  checkDecl :: Declaration Void -> Array LintWarning
  checkDecl decl = case decl of
    DeclForeign _ _ (ForeignValue (Labeled { value }))
      | arrows value >= 2 ->
          [ notice "CurriedForeignImport" Hint "Import a foreign function of several arguments as Fn2/EffectFn2/… and call it with runFn2/runEffectFn2/…" (rangeOf decl) ]
    _ -> []

  arrows = case _ of
    TypeArrow _ _ result -> 1 + arrows result
    TypeForall _ _ _ body -> arrows body
    TypeConstrained _ _ body -> arrows body
    TypeParens (Wrapped { value }) -> arrows value
    _ -> 0
