module Purslint.Rules.OpenImport where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Purslint.Rule (Rule, RuleContext, mkRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), notice)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (ImportDecl(..), Module(..), ModuleHeader(..), ModuleName(..), Name(..))

-- | Elements of PureScript Style #99: name what you import, or import the module
-- | qualified, so a reader can tell where every name comes from. Prelude may stay open.
openImportRule :: Rule
openImportRule = mkRule (RuleId "OpenImport") check
  where
  check :: RuleContext -> Module Void -> Array LintWarning
  check _ctx (Module { header: ModuleHeader header }) = header.imports # Array.mapMaybe openImport

  openImport decl@(ImportDecl imp) = case imp.names, imp.qualified, imp.module of
    Nothing, Nothing, Name { name: ModuleName moduleName } | moduleName /= "Prelude" ->
      Just (notice "OpenImport" Hint ("List what you use from " <> moduleName <> ", or import it qualified") (rangeOf decl))
    _, _, _ -> Nothing
