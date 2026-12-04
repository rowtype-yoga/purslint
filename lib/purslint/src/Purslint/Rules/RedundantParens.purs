module Purslint.Rules.RedundantParens where

import Prelude
import Prim hiding (Type)

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..), maybe)
import Data.Tuple (snd)
import Data.Tuple.Nested ((/\))
import Purslint.Layout (printNodeAsIs)
import Purslint.Precedence (needsParens, shapeOf)
import Purslint.Print (printBinder, printType)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (AppSpine(..), Binder(..), Expr(..), Labeled(..), RecordLabeled(..), Row(..), Separated(..), Type(..), Wrapped(..))

-- | Rule: parentheses that change nothing: around atoms, around applications that aren't
-- | arguments, around a lambda, case, if, let, do or ado that ends a call (`f 1 (case _ of …)`),
-- | and around anything between delimiters, like `[ (a + b) ]`. Patterns and types too.
-- | Kept where they matter: `(a + b) * c`, `f (g x)`, `f (-1)`, `(\x -> x) <> y`, `(_ + 1)`.
redundantParensRule :: Rule
redundantParensRule = mkVisitorRule (RuleId "RedundantParens") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx =
    { onExpr: checkExpr ctx
    , onDecl: const []
    , onBinder: checkBinder
    , onType: checkType
    }

  -- Parentheses are redundant where what they hold wouldn't need them; they stay around
  -- operator and record sections like (_ + 1), which they delimit.
  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case expr of
    ExprParens (Wrapped { value: inner })
      | not (isSection inner)
      , not (needsParens (surroundings ctx (rangeOf expr)) (rangeOf expr) (shapeOf inner)) ->
          [ mkWarning expr inner "Redundant parentheses" ]
    ExprCase caseExpr -> NEA.toArray caseExpr.branches # Array.concatMap checkCaseBranch
    _ -> []

  surroundings ctx range =
    { before: ctx.tokenBefore range.start
    , after: ctx.tokenAfter range.end
    , lineStart: maybe range.start.column _.range.start.column (ctx.tokenAfter { line: range.start.line, column: 0 })
    }

  -- Operator and record sections, which the parentheses delimit; `case _ of` and
  -- `if _ then` delimit themselves.
  isSection = case _ of
    ExprSection _ -> true
    ExprOp left operations -> isSection left || Array.any (isSection <<< snd) (NEA.toArray operations)
    ExprRecordAccessor { expr } -> isSection expr
    ExprRecordUpdate record _ -> isSection record
    ExprApp function args -> isSection function || Array.any argumentIsSection (NEA.toArray args)
    _ -> false

  argumentIsSection = case _ of
    AppTerm term -> isSection term
    _ -> false

  -- Check case branch patterns
  checkCaseBranch :: _ -> Array LintWarning
  checkCaseBranch (binders /\ _) = separatedToArray binders # Array.mapMaybe checkTopLevelBinderParens

  -- Check for redundant parens around a top-level case pattern
  -- e.g., case x of (Just y) -> ... should be Just y -> ...
  checkTopLevelBinderParens :: Binder Void -> Maybe LintWarning
  checkTopLevelBinderParens = case _ of
    outer@(BinderParens (Wrapped { value: inner })) ->
      -- Parens are redundant unless inner is a typed binder or operator pattern
      case inner of
        BinderTyped _ _ _ -> Nothing  -- (x :: Type) needs parens
        BinderOp _ _ -> Nothing       -- (a : as) needs parens for cons
        _ -> Just $ mkBinderWarning outer inner "Redundant parentheses around case pattern"
    _ -> Nothing

  separatedToArray :: forall a. Separated a -> Array a
  separatedToArray (Separated { head, tail }) = Array.cons head (map snd tail)

  mkWarning :: Expr Void -> Expr Void -> String -> LintWarning
  mkWarning outer inner msg = LintWarning
    { ruleId: RuleId "RedundantParens"
    , message: WarningMessage msg
    , range: rangeOf outer
    , severity: Hint
    , suggestion: Just $ Suggestion
        { replacement: ReplacementText (printNodeAsIs inner)
        , description: SuggestionDescription "Remove unnecessary parentheses"
          , requiredImports: []
        }
    }

  -- Check binders (patterns) for redundant parens
  checkBinder :: Binder Void -> Array LintWarning
  checkBinder = case _ of
    -- Nested parens in patterns: ((x))
    outer@(BinderParens (Wrapped { value: inner@(BinderParens _) })) ->
      [ mkBinderWarning outer inner "Redundant nested parentheses in pattern" ]
    -- Parens around atomic patterns in constructor args
    BinderConstructor _ args ->
      args # Array.mapMaybe checkAtomicBinderParens
    -- Parens around atomic patterns in array patterns
    BinderArray (Wrapped { value: Just (Separated { head, tail }) }) ->
      let
        allBinders = Array.cons head (map snd tail)
      in
        allBinders # Array.mapMaybe checkAtomicBinderParens
    -- Parens around atomic patterns in record patterns
    BinderRecord (Wrapped { value: Just (Separated { head, tail }) }) ->
      let
        allFields = Array.cons head (map snd tail)
      in
        allFields # Array.mapMaybe checkRecordBinderField
    _ -> []

  -- Check if a binder is atomic (never needs parens)
  isAtomicBinder :: Binder Void -> Boolean
  isAtomicBinder = case _ of
    BinderWildcard _ -> true
    BinderVar _ -> true
    BinderBoolean _ _ -> true
    BinderChar _ _ -> true
    BinderString _ _ -> true
    BinderInt Nothing _ _ -> true -- No negation
    BinderNumber Nothing _ _ -> true -- No negation
    BinderArray _ -> true
    BinderRecord _ -> true
    BinderParens _ -> true
    -- Constructor with args needs parens, constructor without args is atomic
    BinderConstructor _ args -> Array.null args
    _ -> false

  checkAtomicBinderParens :: Binder Void -> Maybe LintWarning
  checkAtomicBinderParens = case _ of
    outer@(BinderParens (Wrapped { value: inner }))
      | isAtomicBinder inner -> Just $ mkBinderWarning outer inner "Redundant parentheses in pattern"
    _ -> Nothing

  checkRecordBinderField :: RecordLabeled (Binder Void) -> Maybe LintWarning
  checkRecordBinderField = case _ of
    RecordField _ _ outer@(BinderParens (Wrapped { value: inner }))
      | isAtomicBinder inner -> Just $ mkBinderWarning outer inner "Redundant parentheses in record pattern"
    RecordPun _ -> Nothing
    RecordField _ _ _ -> Nothing

  mkBinderWarning :: Binder Void -> Binder Void -> String -> LintWarning
  mkBinderWarning outer inner msg = LintWarning
    { ruleId: RuleId "RedundantParens"
    , message: WarningMessage msg
    , range: rangeOf outer
    , severity: Hint
    , suggestion: Just $ Suggestion
        { replacement: ReplacementText (printBinder inner)
        , description: SuggestionDescription "Remove unnecessary parentheses"
          , requiredImports: []
        }
    }

  -- ============================================================================
  -- TYPE-LEVEL CHECKS
  -- ============================================================================

  -- Check types for redundant parens
  checkType :: Type Void -> Array LintWarning
  checkType = case _ of
    -- Nested parens: ((Int))
    outer@(TypeParens (Wrapped { value: inner@(TypeParens _) })) ->
      [ mkTypeWarning outer inner "Redundant nested parentheses in type" ]
    
    -- Type application with atomic arg: Maybe (Int) -> Maybe Int
    TypeApp _ args ->
      NEA.toArray args # Array.mapMaybe checkAtomicTypeParens
    
    -- Arrow left side: (Int) -> String -> Int -> String
    -- But NOT (a -> b) -> c (function type needs parens)
    TypeArrow left _ _ ->
      Array.fromFoldable $ checkSimpleTypeParens "Redundant parentheses in function argument type" left
    
    -- Record row types: { x :: (Int) } -> { x :: Int }
    TypeRecord (Wrapped { value: Row { labels: Just (Separated { head, tail }) } }) ->
      let allLabels = Array.cons head (map snd tail)
      in allLabels # Array.mapMaybe checkLabeledTypeParens
    
    -- Constrained type: (Show a) => ... is actually fine in PureScript
    -- The parens are optional but conventional, so don't flag
    
    _ -> []

  -- Check if a type is atomic (never needs parens)
  isAtomicType :: Type Void -> Boolean
  isAtomicType = case _ of
    TypeVar _ -> true
    TypeConstructor _ -> true
    TypeWildcard _ -> true
    TypeHole _ -> true
    TypeString _ _ -> true
    TypeInt Nothing _ _ -> true  -- No negation
    TypeRow _ -> true
    TypeRecord _ -> true
    TypeParens _ -> true
    TypeOpName _ -> true
    TypeArrowName _ -> true
    _ -> false

  -- Check if a type is simple enough that outer parens are redundant
  -- More permissive than atomic - includes applications
  isSimpleType :: Type Void -> Boolean
  isSimpleType = case _ of
    TypeVar _ -> true
    TypeConstructor _ -> true
    TypeWildcard _ -> true
    TypeHole _ -> true
    TypeString _ _ -> true
    TypeInt Nothing _ _ -> true
    TypeRow _ -> true
    TypeRecord _ -> true
    TypeParens _ -> false  -- Will be caught by nested check
    TypeOpName _ -> true
    TypeArrowName _ -> true
    TypeApp _ _ -> true  -- f a b is simple
    TypeOp _ _ -> true   -- a + b is simple (at top level)
    -- NOT simple: TypeArrow, TypeForall, TypeConstrained, TypeKinded
    _ -> false

  checkAtomicTypeParens :: Type Void -> Maybe LintWarning
  checkAtomicTypeParens = case _ of
    outer@(TypeParens (Wrapped { value: inner }))
      | isAtomicType inner -> Just $ mkTypeWarning outer inner "Redundant parentheses in type argument"
    _ -> Nothing

  checkSimpleTypeParens :: String -> Type Void -> Maybe LintWarning
  checkSimpleTypeParens msg = case _ of
    outer@(TypeParens (Wrapped { value: inner }))
      | isSimpleType inner -> Just $ mkTypeWarning outer inner msg
    _ -> Nothing

  checkLabeledTypeParens :: Labeled _ (Type Void) -> Maybe LintWarning
  checkLabeledTypeParens (Labeled { value: typ }) =
    checkAtomicTypeParens typ

  mkTypeWarning :: Type Void -> Type Void -> String -> LintWarning
  mkTypeWarning outer inner msg = LintWarning
    { ruleId: RuleId "RedundantParens"
    , message: WarningMessage msg
    , range: rangeOf outer
    , severity: Hint
    , suggestion: Just $ Suggestion
        { replacement: ReplacementText (printType inner)
        , description: SuggestionDescription "Remove unnecessary parentheses"
          , requiredImports: []
        }
    }

