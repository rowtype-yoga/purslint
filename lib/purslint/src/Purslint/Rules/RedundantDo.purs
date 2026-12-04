module Purslint.Rules.RedundantDo where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..), maybe)
import Purslint.Precedence (needsParens, shapeOf)
import Data.Monoid (power)
import Purslint.Layout (printNodeAsIs, printNodeAt)
import Purslint.Match (singleLine)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (DoStatement(..), Expr(..), Token(..))

-- | HLint: a `do` block with a single expression is that expression. Not a qualified one
-- | such as `React.do`: it names the monad on purpose, and the next hook needs it back. And
-- | not where the expression would need parentheses instead.
redundantDoRule :: Rule
redundantDoRule = mkVisitorRule (RuleId "RedundantDo") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case expr of
    ExprDo { keyword, statements }
      | [ DoDiscard only ] <- NEA.toArray statements
      , unqualified keyword
      -- Where the expression alone would need parentheses, as an argument, `do` is the
      -- lighter way to group it: keep it.
      , not (groupsAnArgument ctx expr only) ->
          [ fixable "RedundantDo" Hint "A do block with a single expression is that expression" range replacement [] ]
      where
      doStart = (rangeOf expr).start
      bodyStart = (rangeOf only).start
      -- A body of several lines below `do` stays exactly where it is: only `do` goes, with
      -- the space before it, so the line above ends cleanly and nothing moves right. So does
      -- one with a comment above it. A one-line body right below joins the line `do` was on.
      { range, replacement } = case ctx.tokenBefore doStart of
        Just before
          | bodyStart.line > doStart.line && before.range.end.line == doStart.line
          , not (singleLine only) || bodyStart.line > doStart.line + 1 ->
              { range: { start: before.range.end, end: (rangeOf expr).end }
              , replacement: "\n" <> power " " bodyStart.column <> printNodeAsIs only
              }
        _ -> { range: rangeOf expr, replacement: printNodeAt doStart.column only }
    _ -> []

  unqualified keyword = case keyword.value of
    TokLowerName Nothing _ -> true
    _ -> false

  groupsAnArgument ctx expr only = needsParens surroundings (rangeOf expr) (shapeOf only)
    where
    start = (rangeOf expr).start
    surroundings =
      { before: ctx.tokenBefore start
      , after: ctx.tokenAfter (rangeOf expr).end
      , lineStart: maybe start.column _.range.start.column (ctx.tokenAfter { line: start.line, column: 0 })
      }
