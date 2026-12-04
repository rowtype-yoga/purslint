module Purslint.Rules.MapFusion where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Purslint.Imports (ImportInfo, hasValue, hasOp)
import Purslint.Print (printExpr)
import Purslint.Layout (printArgument, printOperand)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), Operator(..), QualifiedName(..), Wrapped(..))

-- | Rule: map f (map g x) -> map (f <<< g) x
-- | Also: f <$> (g <$> x) -> (f <<< g) <$> x
-- | Also: x <#> g <#> f -> x <#> (g >>> f)
mapFusionRule :: Rule
mapFusionRule = mkVisitorRule (RuleId "MapFusion") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: map f (map g x)
    ExprApp (ExprIdent qn) args
      | isMap imports qn
      , [AppTerm fExpr, AppTerm innerExpr] <- NEA.toArray args ->
          checkInnerMap imports expr fExpr (unwrapParens innerExpr)
    -- Match: f <$> (g <$> x) or f <$> g <$> x
    ExprOp fExpr ops
      | NEA.length ops >= 1 ->
          checkOpChain imports expr fExpr (NEA.toArray ops)
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  -- Check function application form: map f (map g x)
  checkInnerMap :: ImportInfo -> Expr Void -> Expr Void -> Expr Void -> Array LintWarning
  checkInnerMap imports fullExpr fExpr innerExpr = 
    case innerExpr of
      ExprApp mapFn innerArgs
        | isMapApp imports mapFn
        , [AppTerm gExpr, AppTerm xExpr] <- NEA.toArray innerArgs ->
            mkFusionWarning fullExpr fExpr gExpr xExpr "map"
      -- Also check: map f (g <$> x)
      ExprOp gExpr innerOps
        | [Tuple qn xExpr] <- NEA.toArray innerOps
        , isMapOp imports qn ->
            mkFusionWarning fullExpr fExpr gExpr xExpr "map"
      _ -> []

  -- Check operator form: f <$> (g <$> x) or f <$> g <$> x
  checkOpChain :: ImportInfo -> Expr Void -> Expr Void -> Array (Tuple (QualifiedName Operator) (Expr Void)) -> Array LintWarning
  checkOpChain imports fullExpr fExpr ops = 
    case ops of
      -- f <$> (g <$> x) - inner is parenthesized
      [Tuple op1 innerExpr]
        | isMapOp imports op1 ->
            checkInnerOpExpr imports fullExpr fExpr (unwrapParens innerExpr)
      -- x <#> g <#> f - flipped map chain
      [Tuple op1 gExpr, Tuple op2 fExpr']
        | isFlippedMapOp imports op1
        , isFlippedMapOp imports op2 ->
            let
              x = printExpr fExpr  -- fExpr is actually x in this case
              g = printOperand gExpr
              f = printOperand fExpr'
              replacement = x <> " <#> (" <> g <> " >>> " <> f <> ")"
            in
              [ LintWarning
                  { ruleId: RuleId "MapFusion"
                  , message: WarningMessage "Fuse nested maps using composition"
                  , range: rangeOf fullExpr
                  , severity: Hint
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText replacement
                      , description: SuggestionDescription "x <#> g <#> f can be replaced with x <#> (g >>> f)"
                        , requiredImports: []
                      }
                  }
              ]
      _ -> []

  -- Helper: check the inner expression of f <$> (...)
  checkInnerOpExpr :: ImportInfo -> Expr Void -> Expr Void -> Expr Void -> Array LintWarning
  checkInnerOpExpr imports fullExpr fExpr inner = case inner of
    ExprOp gExpr innerOps
      | [Tuple op2 xExpr] <- NEA.toArray innerOps
      , isMapOp imports op2 ->
          mkFusionWarning fullExpr fExpr gExpr xExpr "<$>"
    ExprApp mapFn innerArgs
      | isMapApp imports mapFn
      , [AppTerm gExpr, AppTerm xExpr] <- NEA.toArray innerArgs ->
          mkFusionWarning fullExpr fExpr gExpr xExpr "<$>"
    _ -> []

  mkFusionWarning :: Expr Void -> Expr Void -> Expr Void -> Expr Void -> String -> Array LintWarning
  mkFusionWarning fullExpr fExpr gExpr xExpr style =
    let
      f = printExpr fExpr
      g = printOperand gExpr
      x = printArgument xExpr
      replacement = case style of
        "<$>" -> "(" <> f <> " <<< " <> g <> ") <$> " <> x
        _ -> "map (" <> f <> " <<< " <> g <> ") " <> x
    in
      [ LintWarning
          { ruleId: RuleId "MapFusion"
          , message: WarningMessage "Fuse nested maps using composition"
          , range: rangeOf fullExpr
          , severity: Hint
          , suggestion: Just $ Suggestion
              { replacement: ReplacementText replacement
              , description: SuggestionDescription "Nested maps can be fused with composition"
                , requiredImports: []
              }
          }
      ]

  isMapApp :: ImportInfo -> Expr Void -> Boolean
  isMapApp imports (ExprIdent qn) = isMap imports qn
  isMapApp _ _ = false

  isMap :: ImportInfo -> QualifiedName Ident -> Boolean
  isMap imports (QualifiedName { module: Nothing, name: Ident name }) = 
    name == "map" && hasValue imports "map"
  isMap _ _ = false

  isMapOp :: ImportInfo -> QualifiedName Operator -> Boolean
  isMapOp imports (QualifiedName { module: Nothing, name: Operator op }) = 
    (op == "<$>" || op == "<$$>") && hasOp imports "<$>"
  isMapOp _ _ = false

  isFlippedMapOp :: ImportInfo -> QualifiedName Operator -> Boolean
  isFlippedMapOp imports (QualifiedName { module: Nothing, name: Operator op }) = 
    (op == "<#>" || op == "<##>") && hasOp imports "<#>"
  isFlippedMapOp _ _ = false

