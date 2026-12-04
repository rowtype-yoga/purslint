module Purslint.Rules.UseVoidLeft where

import Prelude

import Data.Maybe (Maybe(..))
import Purslint.Layout (printArgument, printOperand)
import Purslint.Match (applied, isName, notParenthesised, operation)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr)

-- | HLint: replacing every value with a constant is `<$`; `map (const x) m` and
-- | `const x <$> m` are `x <$ m`, and `m *> pure x` is `m $> x`.
useVoidLeftRule :: Rule
useVoidLeftRule = mkVisitorRule (RuleId "UseVoidLeft") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = notParenthesised checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case applied "map" expr, operation expr of
    Just [ function, structure ], _ | Just [ value ] <- applied "const" function ->
      fix (printOperand value <> " <$ " <> printOperand structure)
    _, Just { left, operator: "<$>", right } | Just [ value ] <- applied "const" left ->
      fix (printOperand value <> " <$ " <> printOperand right)
    _, Just { left, operator: "*>", right } | Just [ value ] <- applied "pure" right, not (isName "unit" value) ->
      fix (printOperand left <> " $> " <> printArgument value)
    _, _ -> []
    where
    fix replacement = [ fixable "UseVoidLeft" Hint "Replacing every value with a constant is <$ or $>" (rangeOf expr) replacement [] ]
