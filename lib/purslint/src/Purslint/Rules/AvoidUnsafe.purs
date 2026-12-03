module Purslint.Rules.AvoidUnsafe where

import Prelude

import Data.Array as Array
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), notice)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..), Ident(..), QualifiedName(..))

-- | Elements of PureScript Style #57 and #64: `unsafeCoerce` and `unsafePerformEffect`
-- | switch the type checker off. Decode, or thread the effect through instead.
avoidUnsafeRule :: Rule
avoidUnsafeRule = mkVisitorRule (RuleId "AvoidUnsafe") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case expr of
    ExprIdent (QualifiedName { name: Ident name })
      | Array.elem name [ "unsafeCoerce", "unsafePerformEffect" ] ->
          [ notice "AvoidUnsafe" Hint (name <> " switches off the type checker: decode the value or pass the effect along instead") (rangeOf expr) ]
    _ -> []
