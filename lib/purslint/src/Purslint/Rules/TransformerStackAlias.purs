module Purslint.Rules.TransformerStackAlias where

import Prelude
import Prim hiding (Type)

import Data.Array as Array
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), notice)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Declaration(..), Proper(..), QualifiedName(..), Type(..), Wrapped(..))

-- | Elements of PureScript Style #43: a monad transformer stack deserves a newtype with
-- | derived instances, not a type alias that leaks the stack into every signature.
transformerStackAliasRule :: Rule
transformerStackAliasRule = mkVisitorRule (RuleId "TransformerStackAlias") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onDecl = checkDecl }

  checkDecl :: Declaration Void -> Array LintWarning
  checkDecl decl = case decl of
    DeclType _ _ typ | isTransformer (headOf typ) ->
      [ notice "TransformerStackAlias" Hint "A transformer stack reads better as a newtype with derived instances than as a type alias" (rangeOf decl) ]
    _ -> []

  headOf = case _ of
    TypeApp head _ -> headOf head
    TypeParens (Wrapped { value }) -> headOf value
    typ -> typ

  isTransformer = case _ of
    TypeConstructor (QualifiedName { name: Proper name }) ->
      Array.elem name [ "ReaderT", "StateT", "ExceptT", "WriterT", "MaybeT", "ContT", "RWST" ]
    _ -> false
