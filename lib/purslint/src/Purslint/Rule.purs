module Purslint.Rule where

import Prelude

import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo)
import Purslint.Types (LintWarning, RuleId)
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

-- | A lint rule: what it finds looking at the module as a whole, then what its visitor finds
-- | at each node. The runner walks the module once for all visitors.
type Rule =
  { ruleId :: RuleId
  , moduleCheck :: RuleContext -> Module Void -> Array LintWarning
  , visitor :: Maybe (RuleContext -> RuleVisitor)
  }

-- | Create a rule that looks at the whole module at once
mkRule :: RuleId -> (RuleContext -> Module Void -> Array LintWarning) -> Rule
mkRule ruleId moduleCheck = { ruleId, moduleCheck, visitor: Nothing }

-- | Create a rule that looks at one node of the module at a time
mkVisitorRule :: RuleId -> (RuleContext -> RuleVisitor) -> Rule
mkVisitorRule ruleId visitor = { ruleId, moduleCheck: mempty, visitor: Just visitor }

-- | Create a rule that looks at the whole module and at each of its nodes
mkModuleAndVisitorRule :: RuleId -> (RuleContext -> Module Void -> Array LintWarning) -> (RuleContext -> RuleVisitor) -> Rule
mkModuleAndVisitorRule ruleId moduleCheck visitor = { ruleId, moduleCheck, visitor: Just visitor }

