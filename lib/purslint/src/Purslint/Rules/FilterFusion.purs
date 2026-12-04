module Purslint.Rules.FilterFusion where

import Prelude

import Data.Array as Array
import Data.Identity (Identity(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (un)
import Purslint.Imports (hasOp)
import Purslint.Layout (printArgument, printOperand, printed)
import Purslint.Match (applied, lambdaOf, notParenthesised, operation, singleLine, unparen)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import Purslint.Variables (boundBy, variablesIn)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor, defaultVisitorM, foldMapExpr, rewriteExprBottomUpM)
import PureScript.CST.Types (Expr(..), Ident(..), QualifiedName(..), Token(..))

-- | HLint: `filter p (filter q xs)` walks the structure twice;
-- | `filter (\x -> q x && p x) xs` walks it once. Each predicate is written out for the
-- | element, so `(_ < 10)` becomes `x < 10` and `\y -> y > 2` becomes `x > 2`.
filterFusionRule :: Rule
filterFusionRule = mkVisitorRule (RuleId "FilterFusion") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = notParenthesised (checkExpr ctx) }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case applied "filter" expr of
    Just [ outer, inner ]
      | Just [ first, structure ] <- applied "filter" inner
      , hasOp ctx.imports "&&"
      , singleLine expr ->
          [ fixable "FilterFusion" Hint "Two filters in a row are one filter with &&" (rangeOf expr)
              ("filter (\\" <> element <> " -> " <> conjunct first <> " && " <> conjunct outer <> ") " <> printArgument structure)
              []
          ]
      where
      element = elementName first outer
      conjunct predicate = case appliedTo element predicate of
        { code, tight: true } -> code
        { code } -> "(" <> code <> ")"
    _ -> []

-- | The name for the element: a lambda's own parameter when the other predicate doesn't
-- | mention it, else the first of a few short names neither predicate uses.
elementName :: Expr Void -> Expr Void -> String
elementName first outer = fromMaybe fallback (Array.find usable (parameterOf first <> parameterOf outer))
  where
  used = variablesIn first <> variablesIn outer
  usable name = renamableTo name first && renamableTo name outer
  fallback = fromMaybe "filtered" (Array.find (\name -> not (Array.elem name used)) [ "x", "y", "z", "item", "element" ])

  parameterOf predicate = case lambdaOf predicate of
    Just { parameters: [ parameter ] } -> [ parameter ]
    _ -> []

  -- A lambda can take the name when it is its own, or when its body neither mentions nor binds it.
  renamableTo name predicate = case lambdaOf predicate of
    Just { parameters: [ parameter ], body } -> parameter == name || not (Array.elem name (variablesIn body <> bindersIn body))
    _ -> not (Array.elem name (variablesIn predicate))

-- | The predicate applied to the element, and whether it binds tighter than `&&`.
appliedTo :: String -> Expr Void -> { code :: String, tight :: Boolean }
appliedTo element predicate = case operation predicate, lambdaOf predicate of
  Just { left, operator, right }, _
    | isSection left -> { code: element <> " " <> operator <> " " <> printOperand right, tight: tighterThanAnd operator }
    | isSection right -> { code: printOperand left <> " " <> operator <> " " <> element, tight: tighterThanAnd operator }
  _, Just { parameters: [ parameter ], body }
    | Just body' <- rewritten parameter body -> { code: printed body', tight: tightExpr body' }
  _, _ -> { code: printArgument predicate <> " " <> element, tight: true }
  where
  rewritten parameter body
    | parameter == element = Just body
    | Array.elem parameter (bindersIn body) || Array.elem parameter (punsIn body) = Nothing
    | otherwise = Just (un Identity (rewriteExprBottomUpM (defaultVisitorM { onExpr = Identity <<< rename parameter }) body))

  rename parameter = case _ of
    ExprIdent (QualifiedName name@{ module: Nothing, name: Ident used }) | used == parameter ->
      ExprIdent (QualifiedName name { name = Ident element, token = name.token { value = TokLowerName Nothing element } })
    expr -> expr

  tightExpr expr = case unparen expr of
    ExprOp _ _ -> case operation expr of
      Just { operator } -> tighterThanAnd operator
      Nothing -> false
    ExprApp _ _ -> true
    ExprIdent _ -> true
    ExprBoolean _ _ -> true
    ExprParens _ -> true
    ExprRecordAccessor _ -> true
    _ -> false

isSection :: Expr Void -> Boolean
isSection expr = case unparen expr of
  ExprSection _ -> true
  _ -> false

-- | Operators the Prelude declares to bind tighter than `&&` (infixr 3).
tighterThanAnd :: String -> Boolean
tighterThanAnd operator = Array.elem operator [ "==", "/=", "<", ">", "<=", ">=", "+", "-", "*", "/", "<>", "<<<", ">>>", "<$>", "<*>" ]

-- | Every name bound anywhere inside: lambda, case and do patterns, and let bindings.
bindersIn :: Expr Void -> Array String
bindersIn = foldMapExpr defaultMonoidalVisitor
  { onBinder = boundBy
  , onExpr = case _ of
      ExprLet _ -> [ "*let*" ]
      _ -> []
  }

-- | Record puns `{ x }` mention a name that renaming the identifier would not reach.
punsIn :: Expr Void -> Array String
punsIn expr = Array.difference (variablesIn expr) (foldMapExpr defaultMonoidalVisitor { onExpr = identifiers } expr)
  where
  identifiers = case _ of
    ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> [ name ]
    _ -> []
