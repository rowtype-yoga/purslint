module Purslint.Rules.EffectEither where

import Prelude
import Prim hiding (Type)

import Data.Array.NonEmpty as NEA
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), notice)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Proper(..), QualifiedName(..), Type(..), Wrapped(..))

-- | Elements of PureScript Style #50: `Effect (Either e a)` runs two error channels at
-- | once. Use `ExceptT e Effect a`, or let the failure be an exception.
effectEitherRule :: Rule
effectEitherRule = mkVisitorRule (RuleId "EffectEither") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onType = checkType }

  checkType :: Type Void -> Array LintWarning
  checkType typ = case typ of
    TypeApp (TypeConstructor (QualifiedName { name: Proper "Effect" })) args
      | isEither (NEA.head args) ->
          [ notice "EffectEither" Hint "Effect (Either e a) has two error channels: use ExceptT e Effect a, or throw" (rangeOf typ) ]
    _ -> []

  isEither = case _ of
    TypeApp (TypeConstructor (QualifiedName { name: Proper "Either" })) _ -> true
    TypeParens (Wrapped { value }) -> isEither value
    _ -> false
