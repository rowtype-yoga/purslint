module Purslint.Runner where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..))
import Data.Lazy (Lazy, defer, force)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.String as String
import Data.Tuple.Nested ((/\))
import Data.Newtype (un)
import PureScript.CST (RecoveredParserResult(..), parseExpr, parseModule)
import PureScript.CST.Errors (printParseError)
import PureScript.CST.Range (tokensOf)
import PureScript.CST.Range.TokenList as TokenList
import PureScript.CST.Types (ImportDecl(..), Module(..), ModuleHeader(..), ModuleName(..), Name(..), Expr(..), SourcePos, SourceToken, Token(..))
import Purslint.Fix (applyAllFixes, extractRange)
import Purslint.Imports (getImportInfo, ImportInfo)
import Purslint.Rule (Rule, RuleContext, RuleVisitor)
import PureScript.CST.Traversal (foldMapModule)
import Purslint.Types (LintResult(..), LintWarning(..), ReplacementText(..), SourceCode(..), Suggestion(..))
import Unsafe.Coerce (unsafeCoerce)

-- | Run a set of rules on source code. Code with syntax errors is not linted: rules only
-- | ever see a module that parsed completely.
runRules :: Array Rule -> SourceCode -> Either String LintResult
runRules rules (SourceCode source) =
  case parseModule source of
    ParseSucceeded m -> Right $ keepPrecedence source (defer \_ -> TokenList.toArray (tokensOf m)) (runOnModule rules (toVoidModule m))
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
  warnings = map (parenthesiseBlockArgument tokens) (Array.sortWith positionOfRule (moduleWarnings <> sharedWalkWarnings))

  tokens = defer \_ -> TokenList.toArray (tokensOf mod)

  ctx :: RuleContext
  ctx = { imports: getImportInfo mod, tokenBefore: tokenBefore tokens }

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
-- | A replacement must bind at least as tightly as the code it replaces: `f x` replaced by
-- | `a + b` inside `2 * f x` must become `2 * (a + b)`. So a replacement that binds more
-- | loosely than the original gets parentheses; parsing both tells how tightly they bind.
keepPrecedence :: String -> Lazy (Array SourceToken) -> LintResult -> LintResult
keepPrecedence source tokens (LintResult result) = LintResult result { warnings = map protect result.warnings }
  where
  protect (LintWarning warning) = case warning.suggestion of
    Just (Suggestion suggestion)
      | Just original <- tightness (extractRange source warning.range)
      , Just replacement <- tightness (un ReplacementText suggestion.replacement)
      , replacement < original
      , not (delimitedBefore warning.range.start && delimitedAfter warning.range) ->
          LintWarning warning { suggestion = Just (Suggestion suggestion { replacement = ReplacementText ("(" <> un ReplacementText suggestion.replacement <> ")") }) }
    _ -> LintWarning warning

  delimitedBefore position = case tokenBefore tokens position of
    Nothing -> true
    Just token -> case token.value of
      TokEquals -> true
      TokRightArrow _ -> true
      TokLeftArrow _ -> true
      TokLeftParen -> true
      TokLeftSquare -> true
      TokLeftBrace -> true
      TokComma -> true
      TokPipe -> true
      TokDoubleColon _ -> true
      TokDot -> true
      TokOperator Nothing operator -> operator == "$" || operator == "#"
      TokLowerName Nothing keyword -> Array.elem keyword [ "in", "then", "else", "of", "do", "ado" ]
      _ -> false

  delimitedAfter range = case tokenFrom tokens range.end of
    Nothing -> true
    Just token
      | token.range.start.line > range.end.line && token.range.start.column <= range.start.column -> true
      | otherwise -> case token.value of
          TokRightParen -> true
          TokRightSquare -> true
          TokRightBrace -> true
          TokComma -> true
          TokPipe -> true
          TokRightArrow _ -> true
          TokLeftArrow _ -> true
          TokEquals -> true
          TokDoubleColon _ -> true
          TokOperator Nothing operator -> operator == "$" || operator == "#"
          TokLowerName Nothing keyword -> Array.elem keyword [ "then", "else", "of", "in", "where" ]
          _ -> false

  tightness text = case parseExpr text of
    ParseSucceeded expr -> Just (bindingStrength expr)
    _ -> Nothing

  bindingStrength = case _ of
    ExprApp _ _ -> 2
    ExprRecordUpdate _ _ -> 2
    ExprOp _ _ -> 1
    ExprInfix _ _ -> 1
    ExprNegate _ _ -> 1
    ExprTyped _ _ _ -> 0
    ExprLambda _ -> 0
    ExprIf _ -> 0
    ExprCase _ -> 0
    ExprLet _ -> 0
    ExprDo _ -> 0
    ExprAdo _ -> 0
    _ -> 3

-- | A lambda, `case`, `if`, `do`, `let` or `ado` may be a function's last argument without
-- | parentheses, as in `pure case x of …`. A fix that replaces one with something else, such
-- | as an application, needs them, or the outer call would swallow its parts.
parenthesiseBlockArgument :: Lazy (Array SourceToken) -> LintWarning -> LintWarning
parenthesiseBlockArgument tokens (LintWarning warning) = case warning.suggestion of
  Just (Suggestion suggestion)
    | Just first <- tokenStartingAt tokens warning.range.start
    , startsBlock first.value
    , Just previous <- tokenBefore tokens warning.range.start
    , endsArgument previous.value
    , not (replacementStartsBlock (un ReplacementText suggestion.replacement)) ->
        LintWarning warning { suggestion = Just (Suggestion suggestion { replacement = ReplacementText ("(" <> un ReplacementText suggestion.replacement <> ")") }) }
  _ -> LintWarning warning
  where
  startsBlock = case _ of
    TokBackslash -> true
    TokLowerName Nothing keyword -> Array.elem keyword [ "case", "if", "do", "ado", "let" ]
    _ -> false

  endsArgument = case _ of
    TokLowerName _ name -> not (Array.elem name keywords)
    TokUpperName _ _ -> true
    TokSymbolName _ _ -> true
    TokRightParen -> true
    TokRightSquare -> true
    TokRightBrace -> true
    TokString _ _ -> true
    TokRawString _ -> true
    TokChar _ _ -> true
    TokInt _ _ -> true
    TokNumber _ _ -> true
    TokHole _ -> true
    TokUnderscore -> true
    _ -> false

  keywords = [ "in", "then", "else", "of", "do", "ado", "let", "if", "case", "where", "forall", "as", "hiding", "infix", "infixl", "infixr" ]

  replacementStartsBlock text = Array.any (\start -> String.take (String.length start) text == start) [ "\\", "case ", "if ", "do\n", "do ", "ado", "let" ]

-- | The last token that ends at or before the position. The module's tokens are only
-- | listed once a rule asks.
tokenBefore :: Lazy (Array SourceToken) -> SourcePos -> Maybe SourceToken
tokenBefore lazyTokens position = Array.index (force lazyTokens) =<< lastIndexEndingBefore (force lazyTokens) position

-- | The first token that starts at or after the position.
tokenFrom :: Lazy (Array SourceToken) -> SourcePos -> Maybe SourceToken
tokenFrom lazyTokens position = Array.index (force lazyTokens) (maybe 0 (_ + 1) (lastIndexEndingBefore (force lazyTokens) position))

-- | The token that starts exactly at the position.
tokenStartingAt :: Lazy (Array SourceToken) -> SourcePos -> Maybe SourceToken
tokenStartingAt lazyTokens position = do
  let tokens = force lazyTokens
  token <- Array.index tokens (maybe 0 (_ + 1) (lastIndexEndingBefore tokens position))
  if token.range.start == position then Just token else Nothing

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
