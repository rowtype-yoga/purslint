module Purslint.Rule where

import Prelude

import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo)
import Purslint.Types (LintWarning, RuleId)
import PureScript.CST.Traversal (foldMapModule)
import PureScript.CST.Types (Binder, Declaration, Expr, Module, Type)
import Data.Void (Void)

-- | Context passed to each rule containing import information
type RuleContext =
  { imports :: ImportInfo
  }

-- | What a rule finds at each binder, declaration, expression and type of a module.
type RuleVisitor =
  { onBinder :: Binder Void -> Array LintWarning
  , onDecl :: Declaration Void -> Array LintWarning
  , onExpr :: Expr Void -> Array LintWarning
  , onType :: Type Void -> Array LintWarning
  }

-- | A lint rule that can analyze a CST module and produce warnings.
-- | A rule with a `visitor` can share one walk of the module with every other such rule.
type Rule =
  { ruleId :: RuleId
  , run :: RuleContext -> Module Void -> Array LintWarning
  , visitor :: Maybe (RuleContext -> RuleVisitor)
  }

-- | Create a rule that looks at the whole module at once
mkRule :: RuleId -> (RuleContext -> Module Void -> Array LintWarning) -> Rule
mkRule ruleId run = { ruleId, run, visitor: Nothing }

-- | Create a rule that looks at one node of the module at a time
mkVisitorRule :: RuleId -> (RuleContext -> RuleVisitor) -> Rule
mkVisitorRule ruleId visitor = { ruleId, run: foldMapModule <<< visitor, visitor: Just visitor }
