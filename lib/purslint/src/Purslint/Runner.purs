module Purslint.Runner where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Tuple (fst, snd)
import Data.Tuple.Nested (type (/\), (/\))
import Data.Newtype (un)
import PureScript.CST (RecoveredParserResult(..), parseModule)
import PureScript.CST.Errors (printParseError)
import PureScript.CST.Types (ImportDecl(..), Module(..), ModuleHeader(..), ModuleName(..), Name(..))
import Purslint.Imports (getImportInfo, ImportInfo)
import Purslint.Rule (Rule, RuleContext, RuleVisitor)
import PureScript.CST.Traversal (foldMapModule)
import Purslint.Types (LintResult(..), LintWarning, SourceCode(..))
import Unsafe.Coerce (unsafeCoerce)

-- | Run a set of rules on source code
runRules :: Array Rule -> SourceCode -> Either String LintResult
runRules rules (SourceCode source) =
  case parseModule source of
    ParseSucceeded m -> Right $ runOnModule rules (toVoidModule m)
    ParseSucceededWithErrors m _ -> Right $ runOnModule rules (toVoidModule m)
    ParseFailed errRec -> Left $ "Parse error at " <> show (errRec.position.line + 1) <> ":" <> show (errRec.position.column + 1) <> ": " <> printParseError errRec.error

-- | Get import info from source code (for debugging)
getImportsFromSource :: SourceCode -> Either String ImportInfo
getImportsFromSource (SourceCode source) =
  case parseModule source of
    ParseSucceeded m -> Right $ getImportInfo (toVoidModule m)
    ParseSucceededWithErrors m _ -> Right $ getImportInfo (toVoidModule m)
    ParseFailed _ -> Left "Parse error"

-- | Get raw module names from imports (for debugging)
getModuleNames :: SourceCode -> Either String (Array String)
getModuleNames (SourceCode source) =
  case parseModule source of
    ParseSucceeded m -> Right $ extractModuleNames (toVoidModule m)
    ParseSucceededWithErrors m _ -> Right $ extractModuleNames (toVoidModule m)
    ParseFailed _ -> Left "Parse error"
  where
  extractModuleNames (Module mod) = do
    let ModuleHeader header = mod.header
    header.imports <#> extractName
  extractName (ImportDecl imp) =
    case imp.module of
      Name { name: ModuleName n } -> n

-- | Run rules on a successfully parsed module.
-- | Rules with a visitor share one walk of the module; the rest walk it themselves.
-- | Warnings come out rule by rule, in the order the rules are given.
runOnModule :: Array Rule -> Module Void -> LintResult
runOnModule rules mod =
  LintResult { warnings, moduleName: getModuleName mod }
  where
  warnings = snd <$> Array.sortWith fst (sharedWalkWarnings <> ownWalkWarnings)

  ctx :: RuleContext
  ctx = { imports: getImportInfo mod }

  numberedRules = Array.mapWithIndex (/\) rules

  visitors = numberedRules # Array.mapMaybe \(index /\ rule) -> rule.visitor <#> \visitor -> index /\ visitor ctx

  sharedWalkWarnings = foldMapModule
    { onBinder: atEachVisitor _.onBinder
    , onDecl: atEachVisitor _.onDecl
    , onExpr: atEachVisitor _.onExpr
    , onType: atEachVisitor _.onType
    }
    mod

  ownWalkWarnings = numberedRules # Array.concatMap \(index /\ rule) -> case rule.visitor of
    Nothing -> (index /\ _) <$> rule.run ctx mod
    Just _ -> []

  atEachVisitor :: forall node. (RuleVisitor -> node -> Array LintWarning) -> node -> Array (Int /\ LintWarning)
  atEachVisitor onNode node = visitors # Array.concatMap \(index /\ visitor) -> (index /\ _) <$> onNode visitor node

-- | Get the module name from a parsed module
getModuleName :: forall e. Module e -> ModuleName
getModuleName mod =
  (header.name # un Name).name
  where
  ModuleHeader header = (mod # un Module).header

-- | Convert a recovered module to a Void module (assuming no errors)
-- | This is safe after ParseSucceeded because there are no error nodes
toVoidModule :: forall e. Module e -> Module Void
toVoidModule = unsafeCoerce
