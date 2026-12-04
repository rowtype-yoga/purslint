module Purslint.Rules.UseMaybe where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Tuple (Tuple(..))
import Purslint.Imports (hasValue)
import Purslint.Layout (printArgument)
import Purslint.Match (isName, notParenthesised, singleLine)
import Purslint.Print (printExpr)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable, importing)
import Purslint.Variables (variablesIn)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Binder(..), Expr(..), Guarded(..), Ident(..), Name(..), Proper(..), QualifiedName(..), Separated(..), Where(..), Wrapped(..))

-- | HLint and Elements of PureScript Style #28: a case over Just and Nothing is `maybe`.
-- | `case m of Just y -> f y; Nothing -> d` is `maybe d f m`. Only for an atomic `d`:
-- | `maybe` evaluates its default even for a Just, where `case` never does. And only where
-- | `maybe` reads better: the Just branch is a plain function, or the lambda it needs keeps
-- | the whole short. A long one-liner is harder to read than the case it replaces.
useMaybeRule :: Rule
useMaybeRule = mkVisitorRule (RuleId "UseMaybe") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = notParenthesised (checkExpr ctx) }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case expr of
    ExprCase { head: Separated { head: scrutinee, tail: [] }, branches }
      | [ first, second ] <- NEA.toArray branches
      , Just { bound, onJust, onNothing } <- branchesOf first second
      , hasValue ctx.imports "maybe"
      , singleLine onJust && singleLine onNothing && singleLine scrutinee
      , not (Array.elem bound (variablesIn onNothing))
      , cheap onNothing
      , { name, replacement } <- rewrite bound onJust onNothing scrutinee
      , readable replacement ->
          [ fixable "UseMaybe" Hint "A case over Just and Nothing is maybe" (rangeOf expr) replacement
              [ importing "Data.Maybe" name ]
          ]
    _ -> []

  -- `Just y -> y` needs no function: that is `fromMaybe`. `case _ of` has no scrutinee to
  -- pass: the result is the function itself.
  rewrite bound onJust onNothing scrutinee = do
    let argument = if isSection scrutinee then "" else " " <> printArgument scrutinee
    if isName bound onJust then { name: "fromMaybe", replacement: "fromMaybe " <> printArgument onNothing <> argument }
    else { name: "maybe", replacement: "maybe " <> printArgument onNothing <> " " <> function bound onJust <> argument }

  isSection = case _ of
    ExprSection _ -> true
    _ -> false

  readable replacement = String.length replacement <= 80
    && (not (String.contains (String.Pattern "(\\") replacement) || String.length replacement <= 50)

  branchesOf first second = case justBranch first, nothingBranch second, justBranch second, nothingBranch first of
    Just { bound, body }, Just onNothing, _, _ -> Just { bound, onJust: body, onNothing }
    _, _, Just { bound, body }, Just onNothing -> Just { bound, onJust: body, onNothing }
    _, _, _, _ -> Nothing

  justBranch (Tuple (Separated { head: BinderConstructor (QualifiedName { name: Proper "Just" }) [ BinderVar (Name { name: Ident bound }) ], tail: [] }) (Unconditional _ (Where { expr: body, bindings: Nothing }))) =
    Just { bound, body }
  justBranch _ = Nothing

  nothingBranch (Tuple (Separated { head: BinderConstructor (QualifiedName { name: Proper "Nothing" }) [], tail: [] }) (Unconditional _ (Where { expr: body, bindings: Nothing }))) =
    Just body
  nothingBranch _ = Nothing

  -- `f y` with `y` only as the last argument is `f`; anything else becomes a lambda.
  function bound body = case body of
    ExprApp head args
      | Just (AppTerm last) <- Array.last (NEA.toArray args)
      , isName bound last
      , not (Array.elem bound (variablesIn head))
      , Array.all (mentionsNot bound) (Array.dropEnd 1 (NEA.toArray args)) ->
          printArgument (ExprApp head args # dropLast)
    _ -> "(\\" <> bound <> " -> " <> printExpr body <> ")"

  cheap expr = case expr of
    ExprIdent _ -> true
    ExprConstructor _ -> true
    ExprInt _ _ -> true
    ExprNumber _ _ -> true
    ExprString _ _ -> true
    ExprChar _ _ -> true
    ExprBoolean _ _ -> true
    ExprArray (Wrapped { value: Nothing }) -> true
    _ -> false

  mentionsNot bound = case _ of
    AppTerm term -> not (Array.elem bound (variablesIn term))
    AppType _ _ -> false

  dropLast = case _ of
    ExprApp head args -> case NEA.fromArray (Array.dropEnd 1 (NEA.toArray args)) of
      Just rest -> ExprApp head rest
      Nothing -> head
    other -> other
