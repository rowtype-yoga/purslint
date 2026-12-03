module Purslint.Rules.LetToDo where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldMap)
import Data.Maybe (Maybe(..))
import Data.Monoid (power)
import Data.String as String
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Print (printToken)
import PureScript.CST.Range (rangeOf, tokensOf)
import PureScript.CST.Range.TokenList as TokenList
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Comment(..), Expr(..), LetIn, LineFeed(..), SourceToken)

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
      <> power " " blockCol <> printAt blockCol (TokenList.toArray (tokensOf letIn.body))

    bindingsAt column = NEA.toArray letIn.bindings # map (printAt column <<< TokenList.toArray <<< tokensOf)

  isComment :: forall lineFeed. Comment lineFeed -> Boolean
  isComment = case _ of
    Comment _ -> true
    _ -> false

  isLine :: Comment LineFeed -> Boolean
  isLine (Line _ _) = true
  isLine _ = false

  -- | Prints the tokens with the first one at the given column, after any comments that
  -- | lead up to it. Every following line moves by the same amount, but at least far enough
  -- | to stay right of that column, as layout needs.
  printAt :: Int -> Array SourceToken -> String
  printAt column tokens = String.trim case Array.uncons tokens of
    Nothing -> ""
    Just { head: first, tail: rest } ->
      foldMap (\comment -> comment <> "\n" <> power " " column) (commentsBefore first)
        <> printToken first.value
        <> foldMap printTrailingComment first.trailingComments
        <> foldMap (printSourceToken (shiftAfter first rest)) rest
    where
    commentsBefore token = token.leadingComments # Array.mapMaybe case _ of
      Comment text -> Just text
      _ -> Nothing

    shiftAfter first rest = do
      let towardsColumn = column - first.range.start.column
      let lineStarts = rest # Array.filter (Array.any isLine <<< _.leadingComments) # map _.range.start.column
      case Array.head (Array.sort lineStarts) of
        Nothing -> towardsColumn
        Just leftmost -> max towardsColumn (column + 2 - leftmost)

  printSourceToken :: Int -> SourceToken -> String
  printSourceToken shiftAmount tok =
    foldMap (printLeadingComment shiftAmount) tok.leadingComments
      <> printToken tok.value
      <> foldMap printTrailingComment tok.trailingComments

  printLeadingComment :: Int -> Comment LineFeed -> String
  printLeadingComment shiftAmount = case _ of
    Comment str -> str
    Space n -> power " " (max 0 (n + shiftAmount))
    Line lf n -> foldMap printLineFeed (Array.replicate n lf)

  printLineFeed :: LineFeed -> String
  printLineFeed = case _ of
    LF -> "\n"
    CRLF -> "\r\n"

  printTrailingComment :: Comment Void -> String
  printTrailingComment = case _ of
    Comment str -> str
    Space n -> power " " n
    Line v _ -> absurd v
