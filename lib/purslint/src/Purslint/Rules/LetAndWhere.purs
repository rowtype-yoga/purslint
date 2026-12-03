module Purslint.Rules.LetAndWhere where

import Prelude

import Data.Maybe (Maybe(..))
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), notice)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Declaration(..), Expr(..), Guarded(..), Where(..))

-- | Elements of PureScript Style #173: a definition that uses both `let … in` and `where`
-- | splits its helpers over two places; pick one.
letAndWhereRule :: Rule
letAndWhereRule = mkVisitorRule (RuleId "LetAndWhere") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onDecl = checkDecl }

  checkDecl :: Declaration Void -> Array LintWarning
  checkDecl decl = case decl of
    DeclValue { guarded: Unconditional _ (Where { expr: ExprLet _, bindings: Just _ }) } ->
      [ notice "LetAndWhere" Hint "The definition has both let … in and where: move the let bindings into the where" (rangeOf decl) ]
    _ -> []
