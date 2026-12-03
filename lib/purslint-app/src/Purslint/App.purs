module Purslint.App (Platform, run) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Enum (fromEnum)
import Data.Foldable (for_, sum)
import Data.Traversable (traverse)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.String.CodeUnits as String
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Options.Applicative (Parser, argument, execParserPure, fullDesc, header, help, helper, info, long, many, metavar, progDesc, str, switch, (<**>))
import Options.Applicative.Builder (defaultPrefs)
import Options.Applicative.Types (CompletionResult(..), ParserFailure(ParserFailure), ParserResult(..))
import Options.Applicative.Help.Types (ParserHelp(ParserHelp), renderHelp)
import Purslint.Config (defaultConfig, filterRules, parseConfig)
import Purslint.Fix (applyAllFixes)
import Purslint.Rule (Rule)
import Purslint.Rules.BooleanSimplify (booleanSimplifyRule)
import Purslint.Rules.CollapseLambdas (collapseLambdasRule)
import Purslint.Rules.ConcatMap (concatMapRule)
import Purslint.Rules.EtaReduce (etaReduceRule)
import Purslint.Rules.EtaReduceDecl (etaReduceDeclRule)
import Purslint.Rules.AlternativeLaw (alternativeLawRule)
import Purslint.Rules.EvaluateBool (evaluateBoolRule)
import Purslint.Rules.EvaluateConst (evaluateConstRule)
import Purslint.Rules.EvaluateEither (evaluateEitherRule)
import Purslint.Rules.EvaluateFst (evaluateFstRule)
import Purslint.Rules.MapIdentity (mapIdentityRule)
import Purslint.Rules.FunctorLaw (functorLawRule)
import Purslint.Rules.LetToDo (letToDoRule)
import Purslint.Rules.LetToWhere (letToWhereRule)
import Purslint.Rules.MapFusion (mapFusionRule)
import Purslint.Rules.MonadLaw (monadLawRule)
import Purslint.Rules.MonoidIdentity (monoidIdentityRule)
import Purslint.Rules.NotEqual (notEqualRule)
import Purslint.Rules.NothingBind (nothingBindRule)
import Purslint.Rules.RedundantBind (redundantBindRule)
import Purslint.Rules.RedundantFlip (redundantFlipRule)
import Purslint.Rules.RedundantGuard (redundantGuardRule)
import Purslint.Rules.RedundantId (redundantIdRule)
import Purslint.Rules.RedundantIf (redundantIfRule)
import Purslint.Rules.RedundantNegate (redundantNegateRule)
import Purslint.Rules.RedundantNot (redundantNotRule)
import Purslint.Rules.RedundantReverse (redundantReverseRule)
import Purslint.Rules.UnlessNot (unlessNotRule)
import Purslint.Rules.UseAll (useAllRule)
import Purslint.Rules.UseAnd (useAndRule)
import Purslint.Rules.UseAny (useAnyRule)
import Purslint.Rules.UseApplicative (useApplicativeRule)
import Purslint.Rules.UseApplyFlipped (useApplyFlippedRule)
import Purslint.Rules.UseBimap (useBimapRule)
import Purslint.Rules.UseBindFlip (useBindFlipRule)
import Purslint.Rules.UseBreak (useBreakRule)
import Purslint.Rules.UseComparing (useComparingRule)
import Purslint.Rules.UseConst (useConstRule)
import Purslint.Rules.UseDollar (useDollarRule)
import Purslint.Rules.UseEitherMap (useEitherMapRule)
import Purslint.Rules.UseElemIndex (useElemIndexRule)
import Purslint.Rules.UseFindMap (useFindMapRule)
import Purslint.Rules.UseFold (useFoldRule)
import Purslint.Rules.UseFoldBool (useFoldBoolRule)
import Purslint.Rules.UseFoldMap (useFoldMapRule)
import Purslint.Rules.UseFoldMapId (useFoldMapIdRule)
import Purslint.Rules.UseFor (useForRule)
import Purslint.Rules.UseFromJust (useFromJustRule)
import Purslint.Rules.UseFromMaybe (useFromMaybeRule)
import Purslint.Rules.UseFstSnd (useFstSndRule)
import Purslint.Rules.UseGuard (useGuardRule)
import Purslint.Rules.UseGuardMaybe (useGuardMaybeRule)
import Purslint.Rules.UseHead (useHeadRule)
import Purslint.Rules.UseIsJust (useIsJustRule)
import Purslint.Rules.UseIsNothing (useIsNothingRule)
import Purslint.Rules.UseJoin (useJoinRule)
import Purslint.Rules.UseLastReverse (useLastReverseRule)
import Purslint.Rules.UseMapMaybe (useMapMaybeRule)
import Purslint.Rules.UseMaybeMap (useMaybeMapRule)
import Purslint.Rules.UseMinMax (useMinMaxRule)
import Purslint.Rules.UseMinimumSort (useMinimumSortRule)
import Purslint.Rules.UseNotElem (useNotElemRule)
import Purslint.Rules.UseNull (useNullRule)
import Purslint.Rules.UseCaseOf (useCaseOfRule)
import Purslint.Rules.FlattenCase (flattenCaseRule)
import Purslint.Rules.UseOn (useOnRule)
import Purslint.Rules.UseOr (useOrRule)
import Purslint.Rules.UsePatternGuards (usePatternGuardsRule)
import Purslint.Rules.UseReplicate (useReplicateRule)
import Purslint.Rules.UseSequence (useSequenceRule)
import Purslint.Rules.UseSpan (useSpanRule)
import Purslint.Rules.UseTraverse (useTraverseRule)
import Purslint.Rules.UseTraverseSequence (useTraverseSequenceRule)
import Purslint.Rules.UseUncurry (useUncurryRule)
import Purslint.Rules.UseUnless (useUnlessRule)
import Purslint.Rules.UseUnwrap (useUnwrapRule)
import Purslint.Rules.UseVoid (useVoidRule)
import Purslint.Rules.UseWhen (useWhenRule)
import Purslint.Rules.UseZip (useZipRule)
import Purslint.Rules.WhenNot (whenNotRule)
import Purslint.Rules.RedundantParens (redundantParensRule)
import Purslint.Rules.UseTupleNested (useTupleNestedRule)
import Purslint.Runner (runRules)
import Purslint.Plugin (Plugin)
import Purslint.Plugin.Registry as Registry
import Purslint.Plugin.React as ReactPlugin
import Purslint.Plugin.YogaPostgres as YogaPostgresPlugin
import Purslint.Types (LintResult(..), LintWarning(..), Severity(..), SourceCode(..), Suggestion(..))

type CliOptions =
  { fix :: Boolean
  , listRules :: Boolean
  , initConfig :: Boolean
  , paths :: Array String
  }

-- | All available rules (83 total)
-- | Available plugins
availablePlugins :: Array Plugin
availablePlugins = [ ReactPlugin.plugin, YogaPostgresPlugin.plugin ]

-- | Plugin registry
registry :: Registry.PluginRegistry
registry = Registry.mkRegistry availablePlugins

allRules :: Array Rule
allRules =
  [ alternativeLawRule

  , booleanSimplifyRule
  , collapseLambdasRule
  , concatMapRule
  , etaReduceRule
  , etaReduceDeclRule
  , evaluateBoolRule
  , evaluateConstRule
  , evaluateEitherRule
  , evaluateFstRule
  , mapIdentityRule
  , functorLawRule
  , letToDoRule
  , letToWhereRule
  , mapFusionRule
  , monadLawRule
  , monoidIdentityRule
  , notEqualRule
  , nothingBindRule
  , redundantBindRule
  , redundantFlipRule
  , redundantGuardRule
  , redundantIdRule
  , redundantIfRule
  , redundantNegateRule
  , redundantNotRule
  , redundantParensRule
  , redundantReverseRule
  , unlessNotRule
  , useAllRule
  , useAndRule
  , useAnyRule
  , useApplicativeRule
  , useApplyFlippedRule
  , useBimapRule
  , useBindFlipRule
  , useBreakRule
  , useComparingRule
  , useConstRule
  , useDollarRule
  , useEitherMapRule
  , useElemIndexRule
  , useFindMapRule
  , useFoldRule
  , useFoldBoolRule
  , useFoldMapRule
  , useFoldMapIdRule
  , useForRule
  , useFromJustRule
  , useFromMaybeRule
  , useFstSndRule
  , useGuardRule
  , useGuardMaybeRule
  , useHeadRule
  , useIsJustRule
  , useIsNothingRule
  , useJoinRule
  , useLastReverseRule
  , useMapMaybeRule
  , useMaybeMapRule
  , useMinMaxRule
  , useMinimumSortRule
  , useNotElemRule
  , useNullRule
  , useOnRule
  , useOrRule
  , usePatternGuardsRule
  , useCaseOfRule
  , flattenCaseRule
  , useReplicateRule
  , useSequenceRule
  , useSpanRule
  , useTraverseRule
  , useTraverseSequenceRule
  , useTupleNestedRule
  , useUncurryRule
  , useUnlessRule
  , useUnwrapRule
  , useVoidRule
  , useWhenRule
  , useZipRule
  , whenNotRule
  ]


-- | What purslint needs from the operating system, so the same CLI runs on Node and as a Go executable.
type Platform =
  { arguments :: Effect (Array String)
  , exit :: Int -> Effect Unit
  , fileExists :: String -> Effect Boolean
  , readTextFile :: String -> Effect String
  , writeTextFile :: String -> String -> Effect Unit
  , listDirectory :: String -> Effect (Array String)
  , isDirectory :: String -> Effect Boolean
  }

run :: Platform -> Effect Unit
run platform = do
  arguments <- platform.arguments
  maybeCli <- parseFlags platform arguments
  for_ maybeCli \cli ->
    if cli.listRules then listRules
    else if cli.initConfig then initConfig platform
    else if Array.null cli.paths then showUsage
    else if cli.fix then fixPaths cli.paths
    else lintPaths cli.paths
  where
  fixPaths paths = do
    rules <- enabledRules platform
    void $ sumFor paths (fixPath platform rules)

  lintPaths paths = do
    rules <- enabledRules platform
    totalWarnings <- sumFor paths (lintPath platform rules)
    when (totalWarnings > 0) do
      log ""
      log $ "Total: " <> show totalWarnings <> " warning" <> if totalWarnings == 1 then "" else "s"
      platform.exit 1

enabledRules :: Platform -> Effect (Array Rule)
enabledRules platform = do
  config <- loadConfig platform
  pure (filterRules (allRules <> pluginRules) config)
  where
  pluginRules = Registry.getEnabledRules [ "yoga-react", "yoga-postgres" ] registry

loadConfig :: Platform -> Effect _
loadConfig platform = do
  hasConfig <- platform.fileExists configFile
  if hasConfig then parseConfig <$> platform.readTextFile configFile
  else pure defaultConfig

lintPath :: Platform -> Array Rule -> String -> Effect Int
lintPath platform rules path = do
  files <- pursFilesAt platform path
  sumFor files (lintFile platform rules)

fixPath :: Platform -> Array Rule -> String -> Effect Int
fixPath platform rules path = do
  files <- pursFilesAt platform path
  sumFor files (fixFile platform rules)

lintFile :: Platform -> Array Rule -> String -> Effect Int
lintFile platform rules filePath = do
  content <- platform.readTextFile filePath
  case runRules rules (SourceCode content) of
    Left err -> do
      log $ filePath <> ": " <> err
      pure 0
    Right (LintResult result) -> do
      for_ result.warnings (log <<< formatWarning filePath)
      pure (Array.length result.warnings)

fixFile :: Platform -> Array Rule -> String -> Effect Int
fixFile platform rules filePath = do
  content <- platform.readTextFile filePath
  case runRules rules (SourceCode content) of
    Left err -> do
      log $ filePath <> ": " <> err
      pure 0
    Right result@(LintResult r) -> do
      let fixedContent = applyAllFixes content result
      when (fixedContent /= content) do
        platform.writeTextFile filePath fixedContent
        log $ filePath <> ": fixed " <> show (Array.length r.warnings) <> " issue(s)"
      pure (Array.length r.warnings)

-- | A file stands for itself; a directory for every .purs file below it, skipping hidden directories, node_modules and .spago.
pursFilesAt :: Platform -> String -> Effect (Array String)
pursFilesAt platform path = do
  directory <- platform.isDirectory path
  if directory then findPursFiles platform path
  else pure [ path ]

findPursFiles :: Platform -> String -> Effect (Array String)
findPursFiles platform dir = do
  entries <- platform.listDirectory dir
  Array.concat <$> traverse filesOfEntry (Array.filter (not <<< ignored) entries)
  where
  filesOfEntry entry = do
    let path = dir <> "/" <> entry
    directory <- platform.isDirectory path
    if directory then findPursFiles platform path
    else pure (if String.takeRight 5 entry == ".purs" then [ path ] else [])

  ignored entry = String.take 1 entry == "." || entry == "node_modules"

sumFor :: forall a. Array a -> (a -> Effect Int) -> Effect Int
sumFor items count = sum <$> traverse count items

formatRange :: { start :: { line :: Int, column :: Int }, end :: { line :: Int, column :: Int } } -> String
formatRange r = show (r.start.line + 1) <> ":" <> show (r.start.column + 1) <> "-" <> show (r.end.line + 1) <> ":" <> show (r.end.column + 1)

formatSeverity :: Severity -> String
formatSeverity = case _ of
  Refactor -> "[refactor]"
  Hint -> "[hint]"
  Warning -> "[warning]"
  Error -> "[error]"

formatWarning :: String -> LintWarning -> String
formatWarning filePath (LintWarning w) =
  filePath <> ":" <> formatRange w.range <> " " <> formatSeverity w.severity <> " " <> unwrap w.ruleId <> ": " <> unwrap w.message <> replacement
  where
  replacement = case w.suggestion of
    Nothing -> ""
    Just (Suggestion s) -> "\n  Replace with: " <> unwrap s.replacement

showUsage :: Effect Unit
showUsage = for_ usage log
  where
  usage =
    [ "purslint - a linter for PureScript (83 rules)"
    , ""
    , "Usage: purslint [OPTIONS] [FILES/DIRECTORIES...]"
    , ""
    , "Options:"
    , "  --help     Show this help"
    , "  --fix      Auto-fix issues (where possible)"
    , "  --init     Create a sample .purslintrc"
    , "  --list     List all available rules"
    , ""
    , "Configuration:"
    , "  Create .purslintrc in your project root to disable rules."
    , "  Add one rule name per line (lines starting with # are comments)."
    , ""
    , "Examples:"
    , "  purslint src/             Lint all .purs files in src/"
    , "  purslint --fix src/       Auto-fix issues in src/"
    , "  purslint src/Main.purs    Lint a single file"
    ]

listRules :: Effect Unit
listRules = do
  log $ "Available rules (" <> show (Array.length allRules) <> " total):"
  log ""
  for_ allRules \rule -> log $ "  " <> unwrap rule.ruleId

initConfig :: Platform -> Effect Unit
initConfig platform = do
  hasConfig <- platform.fileExists configFile
  if hasConfig then log ".purslintrc already exists"
  else do
    platform.writeTextFile configFile sampleConfig
    log "Created .purslintrc"
  where
  sampleConfig =
    """# purslint configuration
# Add rule names (one per line) to disable them
# Example:
# EtaReduce
# LetToWhere
"""

configFile :: String
configFile = ".purslintrc"

parseFlags :: Platform -> Array String -> Effect (Maybe CliOptions)
parseFlags platform arguments = case parseFlags' arguments of
  Success cli -> pure (Just cli)
  Failure (ParserFailure pf) -> case pf programName of
    ph@(ParserHelp _) /\ exitCode /\ i /\ _unit -> do
      log $ renderHelp i ph
      platform.exit (fromEnum exitCode)
      pure Nothing
  CompletionInvoked (CompletionResult { execCompletion }) -> do
    executedCompletion <- execCompletion programName
    log executedCompletion
    platform.exit 0
    pure Nothing
  where
  programName = "purslint"

parseFlags' :: Array String -> ParserResult CliOptions
parseFlags' = execParserPure defaultPrefs opts
  where
  opts =
    info (flagsParser <**> helper) $
      fullDesc
        <> progDesc "Lint PureScript source files"
        <> header "purslint - a linter for PureScript"

flagsParser :: Parser CliOptions
flagsParser = ado
  fix <- switch $ long "fix" <> help "Auto-fix issues (where possible)"
  listRules <- switch $ long "list" <> help "List all available rules"
  initConfig <- switch $ long "init" <> help "Create a sample .purslintrc"
  paths <- many $ argument str $ metavar "PATH..."
  in { fix, listRules, initConfig, paths: Array.fromFoldable paths }
