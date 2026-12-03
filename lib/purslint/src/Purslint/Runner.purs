module Purslint.Runner where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..))
import Data.Lazy (Lazy, defer, force)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Data.Newtype (un)
import PureScript.CST (RecoveredParserResult(..), parseModule)
import PureScript.CST.Errors (printParseError)
import PureScript.CST.Range (tokensOf)
import PureScript.CST.Range.TokenList as TokenList
import PureScript.CST.Types (ImportDecl(..), Module(..), ModuleHeader(..), ModuleName(..), Name(..), SourcePos, SourceToken)
import Purslint.Fix (applyAllFixes)
import Purslint.Imports (getImportInfo, ImportInfo)
import Purslint.Rule (Rule, RuleContext, RuleVisitor)
import PureScript.CST.Traversal (foldMapModule)
import Purslint.Types (LintResult(..), LintWarning(..), SourceCode(..))
import Unsafe.Coerce (unsafeCoerce)

-- | Run a set of rules on source code. Code with syntax errors is not linted: rules only
-- | ever see a module that parsed completely.
runRules :: Array Rule -> SourceCode -> Either String LintResult
runRules rules (SourceCode source) =
  case parseModule source of
    ParseSucceeded m -> Right $ runOnModule rules (toVoidModule m)
    ParseSucceededWithErrors _ errors -> Left $ describeParseError (NEA.head errors)
    ParseFailed error -> Left $ describeParseError error
  where
  describeParseError { position, error } = "Parse error at " <> show (position.line + 1) <> ":" <> show (position.column + 1) <> ": " <> printParseError error

-- | Applies the rules' fixes, then again to the result, until the code stops changing:
-- | a fix can uncover or overlap another one. Gives up after ten passes.
fixSource :: Array Rule -> String -> String
fixSource rules = go 10
  where
  go passesLeft source = case runRules rules (SourceCode source) of
    Right result | passesLeft > 0, fixed <- applyAllFixes source result, fixed /= source -> go (passesLeft - 1) fixed
    _ -> source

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
-- | Each rule first looks at the module as a whole; then all visitors share one walk of it.
-- | Warnings come out rule by rule, in the order the rules are given.
runOnModule :: Array Rule -> Module Void -> LintResult
runOnModule rules mod =
  LintResult { warnings, moduleName: getModuleName mod }
  where
  warnings = Array.sortWith positionOfRule (moduleWarnings <> sharedWalkWarnings)

  ctx :: RuleContext
  ctx = { imports: getImportInfo mod, tokenBefore: tokenBefore (defer \_ -> TokenList.toArray (tokensOf mod)) }

  moduleWarnings = rules # Array.concatMap \rule -> rule.moduleCheck ctx mod

  visitors = rules # Array.mapMaybe \rule -> rule.visitor <#> (_ $ ctx)

  sharedWalkWarnings = foldMapModule
    { onBinder: atEachVisitor _.onBinder
    , onDecl: atEachVisitor _.onDecl
    , onExpr: atEachVisitor _.onExpr
    , onType: atEachVisitor _.onType
    }
    mod

  atEachVisitor :: forall node. (RuleVisitor -> node -> Array LintWarning) -> node -> Array LintWarning
  atEachVisitor onNode node = visitors # Array.concatMap \visitor -> onNode visitor node

  positionOfRule (LintWarning w) = Map.lookup w.ruleId rulePositions

  rulePositions = Map.fromFoldable (Array.mapWithIndex (\position rule -> rule.ruleId /\ position) rules)

-- | The last token that ends at or before the position. The module's tokens are only
-- | listed once a rule asks.
tokenBefore :: Lazy (Array SourceToken) -> SourcePos -> Maybe SourceToken
tokenBefore lazyTokens position = Array.index tokens =<< lastEndingBefore 0 (Array.length tokens - 1) Nothing
  where
  tokens = force lazyTokens
  endsBefore token = token.range.end.line < position.line || (token.range.end.line == position.line && token.range.end.column <= position.column)
  lastEndingBefore low high found
    | low > high = found
    | otherwise = do
        let middle = (low + high) / 2
        case Array.index tokens middle of
          Just token | endsBefore token -> lastEndingBefore (middle + 1) high (Just middle)
          _ -> lastEndingBefore low (middle - 1) found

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
