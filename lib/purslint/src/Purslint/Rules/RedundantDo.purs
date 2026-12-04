module Purslint.Rules.RedundantDo where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Monoid (power)
import Purslint.Layout (printNodeAsIs, printNodeAt)
import Purslint.Match (singleLine)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (DoStatement(..), Expr(..))

-- | HLint: a `do` block with a single expression is that expression.
redundantDoRule :: Rule
redundantDoRule = mkVisitorRule (RuleId "RedundantDo") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case expr of
    ExprDo { statements }
      | [ DoDiscard only ] <- NEA.toArray statements ->
          [ fixable "RedundantDo" Hint "A do block with a single expression is that expression" range replacement [] ]
      where
      doStart = (rangeOf expr).start
      bodyStart = (rangeOf only).start
      -- A body of several lines below `do` stays exactly where it is: only `do` goes, with
      -- the space before it, so the line above ends cleanly and nothing moves right. A
      -- one-line body joins the line `do` was on.
      { range, replacement } = case ctx.tokenBefore doStart of
        Just before
          | bodyStart.line > doStart.line && before.range.end.line == doStart.line && not (singleLine only) ->
              { range: { start: before.range.end, end: (rangeOf expr).end }
              , replacement: "\n" <> power " " bodyStart.column <> printNodeAsIs only
              }
        _ -> { range: rangeOf expr, replacement: printNodeAt doStart.column only }
    _ -> []
