module Purslint.Rules.LetToDo where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Monoid (power)
import Data.String as String
import Purslint.Layout (isComment, isLine, printNodeAt)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..), LetIn)

-- | Rule: let x = y in z -> do let x = y; z
-- | Suggests replacing let...in expressions with do notation
letToDoRule :: Rule
letToDoRule = mkVisitorRule (RuleId "LetToDo") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx = case _ of
    expr@(ExprLet letIn) -> [ warning ctx expr letIn ]
    _ -> []

  -- A `let` on a line of its own gets ` do` after the token before it, as in `Just y -> do`,
  -- when no comment sits in between. Otherwise `do` takes the place of `let`, which changes
  -- nothing before it.
  warning :: RuleContext -> Expr Void -> LetIn Void -> LintWarning
  warning ctx expr letIn = LintWarning
    { ruleId: RuleId "LetToDo"
    , message: WarningMessage "let...in can be written using do notation"
    , range: placement.range
    , severity: Refactor
    , suggestion: Just $ Suggestion
        { replacement: ReplacementText placement.replacement
        , description: SuggestionDescription "Convert to do notation"
        , requiredImports: []
        }
    }
    where
    letRange = rangeOf expr
    letCol = letRange.start.column
    onOwnLine = Array.any isLine letIn.keyword.leadingComments

    placement = case tokenToFollow of
      Just token -> { range: { start: token.range.end, end: letRange.end }, replacement: " " <> doBlock letCol }
      Nothing -> { range: letRange, replacement: doBlock (if onOwnLine then letCol + 2 else letCol) }

    tokenToFollow
      | onOwnLine && not (Array.any isComment letIn.keyword.leadingComments) =
          ctx.tokenBefore letRange.start # Array.fromFoldable # Array.filter (not <<< Array.any isComment <<< _.trailingComments) # Array.head
      | otherwise = Nothing

    doBlock blockCol = "do\n"
      <> power " " blockCol <> "let\n"
      <> power " " (blockCol + 2) <> String.joinWith ("\n" <> power " " (blockCol + 2)) (bindingsAt (blockCol + 2)) <> "\n"
      <> power " " blockCol <> printNodeAt blockCol letIn.body

    bindingsAt column = NEA.toArray letIn.bindings # map (printNodeAt column)
