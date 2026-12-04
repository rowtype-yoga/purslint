module Purslint.Runner where

import Purslint.OrphanedImports (dropOrphanedImports)
import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..))
import Data.Lazy (Lazy, defer, force)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as String
import Data.Tuple.Nested ((/\))
import Data.Newtype (un)
import PureScript.CST (RecoveredParserResult(..), parseExpr, parseModule)
import PureScript.CST.Errors (printParseError)
import PureScript.CST.Range (rangeOf, tokensOf)
import PureScript.CST.Range.TokenList as TokenList
import PureScript.CST.Types (ImportDecl(..), Module(..), ModuleHeader(..), ModuleName(..), Name(..), SourcePos, SourceToken)
import Purslint.Fix (applyAllFixes, extractRange)
import Purslint.Imports (getImportInfo, ImportInfo)
import Purslint.Precedence (Shape(..), needsParens, shapeOf)
import Purslint.Rule (Rule, RuleContext, RuleVisitor)
import PureScript.CST.Traversal (defaultMonoidalVisitor, foldMapExpr, foldMapModule)
import Purslint.Variables (boundBy, namesBoundIn, variablesIn)
import Purslint.Types (LintResult(..), LintWarning(..), ReplacementText(..), SourceCode(..), Suggestion(..))
import Unsafe.Coerce (unsafeCoerce)

-- | Run a set of rules on source code. Code with syntax errors is not linted: rules only
-- | ever see a module that parsed completely.
runRules :: Array Rule -> SourceCode -> Either String LintResult
runRules rules (SourceCode source) =
  case parseModule source of
    ParseSucceeded m -> Right $ keepPrecedence source (defer \_ -> TokenList.toArray (tokensOf m)) (respectingOwnNames source (toVoidModule m) (runOnModule rules (toVoidModule m)))
    ParseSucceededWithErrors _ errors -> Left $ describeParseError (NEA.head errors)
    ParseFailed error -> Left $ describeParseError error
  where
  describeParseError { position, error } = "Parse error at " <> show (position.line + 1) <> ":" <> show (position.column + 1) <> ": " <> printParseError error

-- | Leaves out suggestions that would take away a name the module defines itself, outside
-- | the code they replace: a rule that reads `id "column"` as the identity function, where a
-- | `where` clause defines its own `id`, would change what the code does. Names the replaced
-- | code binds itself, like the `x` of `\x -> f x`, may go.
respectingOwnNames :: String -> Module Void -> LintResult -> LintResult
respectingOwnNames source m (LintResult result) = LintResult result { warnings = Array.filter keeps result.warnings }
  where
  ownNames = namesBoundIn m
  keeps (LintWarning warning) = case warning.suggestion of
    -- Only where both sides read as expressions; a declaration's or a statement's text can't
    -- be compared this way.
    Just (Suggestion suggestion)
      | Just original <- wholeExpr (extractRange source warning.range)
      , Just replacement <- wholeExpr (un ReplacementText suggestion.replacement) -> do
          let replacementNames = variablesIn replacement
          let removed = Array.filter (\name -> not (Array.elem name replacementNames)) (variablesIn original)
          let boundInside = bindersIn original
          not (Array.any (\name -> Array.elem name ownNames && not (Array.elem name boundInside)) removed)
    _ -> true

  bindersIn = foldMapExpr defaultMonoidalVisitor { onBinder = boundBy }

  -- The text as one expression, all of it: the parser also reads a mere beginning, like the
  -- `f (Just x)` of a clause `f (Just x) = …`.
  wholeExpr text = case parseExpr text of
    ParseSucceeded expr
      | lastLine <- Array.length (String.split (String.Pattern "\n") (String.trim text)) - 1
      , (rangeOf expr).end.line == lastLine
      , (rangeOf expr).end.column == String.length (fromMaybe "" (Array.last (String.split (String.Pattern "\n") (String.trim text)))) -> Just expr
    _ -> Nothing

-- | Applies the rules' fixes, then again to the result, until the code stops changing:
-- | a fix can uncover or overlap another one. Gives up after ten passes.
fixSource :: Array Rule -> String -> String
fixSource rules original = dropOrphanedImports original (go 10 original)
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

  tokens = defer \_ -> TokenList.toArray (tokensOf mod)

  ctx :: RuleContext
  ctx = { imports: getImportInfo mod, tokenBefore: tokenBefore tokens, tokenAfter: tokenFrom tokens }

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

-- | A replacement goes in parentheses where its shape needs them, between the tokens around
-- | the code it replaces: `f x` replaced by `a + b` inside `2 * f x` becomes `2 * (a + b)`,
-- | and a lambda ending a call, replaced by `const y`, becomes `f (const y)`. A replacement
-- | of the same shape as the code it replaces, or an atom, fits where that code stood.
keepPrecedence :: String -> Lazy (Array SourceToken) -> LintResult -> LintResult
keepPrecedence source tokens (LintResult result) = LintResult result { warnings = map protect result.warnings }
  where
  protect (LintWarning warning) = case warning.suggestion of
    Just (Suggestion suggestion)
      | ParseSucceeded replacement <- parseExpr (un ReplacementText suggestion.replacement)
      , not (fitsWhere warning.range (shapeOf replacement))
      , needsParens (surroundings warning.range) warning.range (shapeOf replacement) ->
          LintWarning warning { suggestion = Just (Suggestion suggestion { replacement = ReplacementText ("(" <> un ReplacementText suggestion.replacement <> ")") }) }
    _ -> LintWarning warning

  fitsWhere range shape = shape == Atom || case parseExpr (extractRange source range) of
    ParseSucceeded original -> shapeOf original == shape
    _ -> false

  surroundings range =
    { before: tokenBefore tokens range.start
    , after: tokenFrom tokens range.end
    , lineStart: maybe range.start.column _.range.start.column (tokenFrom tokens { line: range.start.line, column: 0 })
    }

-- | The last token that ends at or before the position. The module's tokens are only
-- | listed once a rule asks.
tokenBefore :: Lazy (Array SourceToken) -> SourcePos -> Maybe SourceToken
tokenBefore lazyTokens position = Array.index (force lazyTokens) =<< lastIndexEndingBefore (force lazyTokens) position

-- | The first token that starts at or after the position.
tokenFrom :: Lazy (Array SourceToken) -> SourcePos -> Maybe SourceToken
tokenFrom lazyTokens position = Array.index (force lazyTokens) (maybe 0 (_ + 1) (lastIndexEndingBefore (force lazyTokens) position))

lastIndexEndingBefore :: Array SourceToken -> SourcePos -> Maybe Int
lastIndexEndingBefore tokens position = go 0 (Array.length tokens - 1) Nothing
  where
  endsBefore token = token.range.end.line < position.line || (token.range.end.line == position.line && token.range.end.column <= position.column)
  go low high found
    | low > high = found
    | otherwise = do
        let middle = (low + high) / 2
        case Array.index tokens middle of
          Just token | endsBefore token -> go (middle + 1) high (Just middle)
          _ -> go low (middle - 1) found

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
