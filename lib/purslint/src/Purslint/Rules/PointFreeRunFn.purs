module Purslint.Rules.PointFreeRunFn where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.String as String
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), notice)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..), Ident(..), QualifiedName(..))

-- | Elements of PureScript Style #59: `joinPath = runFn2 joinPathImpl` stops the compiler
-- | from inlining the call; spell out the arguments.
pointFreeRunFnRule :: Rule
pointFreeRunFnRule = mkVisitorRule (RuleId "PointFreeRunFn") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case expr of
    ExprApp (ExprIdent (QualifiedName { name: Ident name })) args
      | Just arity <- runnerArity name
      , NEA.length args < arity + 1 ->
          [ notice "PointFreeRunFn" Hint ("Apply " <> name <> " to all of its arguments, so the compiler can inline the call") (rangeOf expr) ]
    _ -> []


-- | How many arguments `runFnN` or `runEffectFnN` passes on: N.
runnerArity :: String -> Maybe Int
runnerArity name = case String.stripPrefix (String.Pattern "runEffectFn") name of
  Just digits -> Int.fromString digits
  Nothing -> String.stripPrefix (String.Pattern "runFn") name >>= Int.fromString
