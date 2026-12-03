module Purslint.Rules.FlattenCase where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..), maybe)
import Data.Monoid (power)
import Data.String as String
import Data.Tuple (Tuple(..))
import Purslint.Layout (commentCount, printNodeAt)
import Purslint.Print (printBinder, printExpr)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor, foldMapBinder, foldMapExpr)
import PureScript.CST.Types (Binder(..), Expr(..), Guarded(..), Ident(..), Name(..), QualifiedName(..), RecordLabeled(..), Separated(..), Where(..), Wrapped(..))

-- | Rule: Nested case expressions with same fallback can use tuple patterns
-- |
-- | case x of
-- |   A -> case y of
-- |     B -> result
-- |     _ -> fallback
-- |   _ -> fallback
-- |
-- | becomes:
-- |
-- | case x, y of
-- |   A, B -> result
-- |   _, _ -> fallback
-- |
-- | Only when that means the same: `y` is a variable (or a field of one) that the outer
-- | patterns don't bind, since `case x, y of` evaluates `y` up front, and the fallback uses
-- | nothing they bind. When the rewrite would drop comments it is only suggested.
flattenCaseRule :: Rule
flattenCaseRule = mkVisitorRule (RuleId "FlattenCase") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case expr of
    ExprCase caseOf
      | Just nested <- nestedLevels caseOf
      , levels <- flattenable nested
      , Array.length levels >= 2
      , Just innermost <- Array.last levels ->
          [ warning expr levels innermost.body nested.fallback ]
    _ -> []

  warning expr levels body fallback = LintWarning
    { ruleId: RuleId "FlattenCase"
    , message: WarningMessage "Nested case expressions with same fallback can be flattened"
    , range: rangeOf expr
    , severity: Hint
    , suggestion:
        if keepsEveryComment then Just $ Suggestion
          { replacement: ReplacementText replacement
          , description: SuggestionDescription $ "Use case with " <> show (Array.length levels) <> " scrutinees instead of nested cases"
          , requiredImports: []
          }
        else Nothing
    }
    where
    armCol = maybe 0 (\first -> (rangeOf first.pattern).start.column) (Array.head levels)
    replacement = "case " <> String.joinWith ", " (printExpr <<< _.scrutinee <$> levels) <> " of\n"
      <> power " " armCol <> String.joinWith ", " (printBinder <<< _.pattern <$> levels) <> " ->" <> armBody body <> "\n"
      <> power " " armCol <> String.joinWith ", " ("_" <$ levels) <> " ->" <> armBody fallback
    armBody e
      | (rangeOf e).start.line == (rangeOf e).end.line = " " <> printNodeAt 0 e
      | otherwise = "\n" <> power " " (armCol + 2) <> printNodeAt (armCol + 2) e
    keepsEveryComment = commentCount expr == commentCount body + commentCount fallback

  -- Each level: a case with one pattern branch and one wildcard fallback branch.
  nestedLevels caseOf = case caseOf.head, NEA.toArray caseOf.branches of
    Separated { head: scrutinee, tail: [] }, [ first, second ]
      | Just pattern <- matchBranch first, Just fallback <- wildcardBranch second -> Just (level scrutinee pattern fallback)
      | Just fallback <- wildcardBranch first, Just pattern <- matchBranch second -> Just (level scrutinee pattern fallback)
    _, _ -> Nothing
    where
    level scrutinee { binder, body } fallback = case body of
      ExprCase inner
        | Just deeper <- nestedLevels inner
        , printExpr deeper.fallback == printExpr fallback ->
            { levels: Array.cons { scrutinee, pattern: binder, body } deeper.levels, fallback }
      _ -> { levels: [ { scrutinee, pattern: binder, body } ], fallback }

  matchBranch (Tuple (Separated { head: binder, tail: [] }) (Unconditional _ (Where { expr: body, bindings: Nothing })))
    | not (isWildcard binder) = Just { binder, body }
  matchBranch _ = Nothing

  wildcardBranch (Tuple (Separated { head: BinderWildcard _, tail: [] }) (Unconditional _ (Where { expr, bindings: Nothing }))) = Just expr
  wildcardBranch _ = Nothing

  isWildcard = case _ of
    BinderWildcard _ -> true
    _ -> false

  -- The longest run of levels that can be flattened: every inner scrutinee is a plain
  -- variable the patterns above don't bind, and the fallback uses no variable they bind.
  flattenable { levels, fallback } = go [] levels
    where
    go taken remaining = case Array.uncons remaining of
      Nothing -> taken
      Just { head: next, tail: rest }
        | Array.null taken || canJoin taken next -> go (Array.snoc taken next) rest
        | otherwise -> taken
    canJoin taken next = case simpleVariable next.scrutinee of
      Just name -> not (Array.elem name boundAbove) && not (Array.any (_ `Array.elem` boundAbove) (variablesIn fallback))
      Nothing -> false
      where
      boundAbove = Array.concatMap (boundBy <<< _.pattern) taken <> boundBy next.pattern

  simpleVariable = case _ of
    ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> Just name
    ExprRecordAccessor { expr } -> simpleVariable expr
    ExprParens (Wrapped { value }) -> simpleVariable value
    _ -> Nothing

  variablesIn = foldMapExpr defaultMonoidalVisitor
    { onExpr = case _ of
        ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> [ name ]
        _ -> []
    }

  boundBy = foldMapBinder defaultMonoidalVisitor
    { onBinder = case _ of
        BinderVar (Name { name: Ident name }) -> [ name ]
        BinderNamed (Name { name: Ident name }) _ _ -> [ name ]
        BinderRecord (Wrapped { value: Just (Separated { head, tail }) }) -> Array.mapMaybe pun (Array.cons head (map (\(Tuple _ field) -> field) tail))
        _ -> []
    }

  pun = case _ of
    RecordPun (Name { name: Ident name }) -> Just name
    RecordField _ _ _ -> Nothing
