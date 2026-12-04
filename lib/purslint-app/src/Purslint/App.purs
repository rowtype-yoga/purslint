module Purslint.App (Platform, FileReport, run, availableRules) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Enum (fromEnum)
import Data.Foldable (foldl, for_, sum, traverse_)
import Data.Traversable (traverse)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as String
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Console (log)
import Options.Applicative (Parser, argument, execParserPure, fullDesc, header, help, helper, info, long, many, metavar, progDesc, str, switch, (<**>))
import Options.Applicative.Builder (defaultPrefs)
import Options.Applicative.Types (CompletionResult(..), ParserFailure(ParserFailure), ParserResult(..))
import Options.Applicative.Help.Types (ParserHelp(ParserHelp), renderHelp)
import Purslint.Config (Config, defaultConfig, filterRules, parseConfig)
import Purslint.Rule (Rule)
import Purslint.Rules.EffectEither (effectEitherRule)
import Purslint.Rules.TransformerStackAlias (transformerStackAliasRule)
import Purslint.Rules.ForeignImplSuffix (foreignImplSuffixRule)
import Purslint.Rules.CurriedForeignImport (curriedForeignImportRule)
import Purslint.Rules.PointFreeRunFn (pointFreeRunFnRule)
import Purslint.Rules.AvoidUnsafe (avoidUnsafeRule)
import Purslint.Rules.ExplicitExports (explicitExportsRule)
import Purslint.Rules.OpenImport (openImportRule)
import Purslint.Rules.LetAndWhere (letAndWhereRule)
import Purslint.Rules.ModuleLength (moduleLengthRule)
import Purslint.Rules.AbbreviationCasing (abbreviationCasingRule)
import Purslint.Rules.UseFieldAccessor (useFieldAccessorRule)
import Purslint.Rules.UseIdentity (useIdentityRule)
import Purslint.Rules.RedundantDo (redundantDoRule)
import Purslint.Rules.RedundantDollar (redundantDollarRule)
import Purslint.Rules.UseMapInDo (useMapInDoRule)
import Purslint.Rules.UseMaybe (useMaybeRule)
import Purslint.Rules.UseCatMaybes (useCatMaybesRule)
import Purslint.Rules.UseElem (useElemRule)
import Purslint.Rules.UseAnyFind (useAnyFindRule)
import Purslint.Rules.CompareWithEmpty (compareWithEmptyRule)
import Purslint.Rules.UseVoidLeft (useVoidLeftRule)
import Purslint.Rules.UseFold (useFoldRule)
import Purslint.Rules.UseFlip (useFlipRule)
import Purslint.Rules.UseComposition (useCompositionRule)
import Purslint.Rules.BooleanIf (booleanIfRule)
import Purslint.Rules.ArithmeticIdentity (arithmeticIdentityRule)
import Purslint.Rules.FilterFusion (filterFusionRule)
import Purslint.Rules.UseLetForPure (useLetForPureRule)
import Purslint.Rules.DiscardedTraverse (discardedTraverseRule)
import Purslint.Rules.UseSum (useSumRule)
import Purslint.Rules.BooleanComparison (booleanComparisonRule)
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
import Purslint.Rules.UseBimap (useBimapRule)
import Purslint.Rules.UseBindFlip (useBindFlipRule)
import Purslint.Rules.UseComparing (useComparingRule)
import Purslint.Rules.UseConst (useConstRule)
import Purslint.Rules.UseEitherMap (useEitherMapRule)
import Purslint.Rules.UseElemIndex (useElemIndexRule)
import Purslint.Rules.UseFindMap (useFindMapRule)
import Purslint.Rules.UseFoldBool (useFoldBoolRule)
import Purslint.Rules.UseFoldMap (useFoldMapRule)
import Purslint.Rules.UseFoldMapId (useFoldMapIdRule)
import Purslint.Rules.UseFor (useForRule)
import Purslint.Rules.UseFromJust (useFromJustRule)
import Purslint.Rules.UseFromMaybe (useFromMaybeRule)
import Purslint.Rules.UseFstSnd (useFstSndRule)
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
import Purslint.Runner (fixSource, runRules)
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

-- | All available rules
-- | Available plugins
availablePlugins :: Array Plugin
availablePlugins = [ ReactPlugin.plugin, YogaPostgresPlugin.plugin ]

-- | Plugin registry
registry :: Registry.PluginRegistry
registry = Registry.mkRegistry availablePlugins

-- | Every rule purslint knows: the core rules and those of the enabled plugins.
availableRules :: Array Rule
availableRules = allRules <> Registry.getEnabledRules [ "yoga-react", "yoga-postgres" ] registry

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
  , useBimapRule
  , useBindFlipRule
  , useComparingRule
  , useConstRule
  , useEitherMapRule
  , useElemIndexRule
  , useFindMapRule
  , useFoldBoolRule
  , useFoldMapRule
  , useFoldMapIdRule
  , useForRule
  , useFromJustRule
  , useFromMaybeRule
  , useFstSndRule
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
  , effectEitherRule
  , transformerStackAliasRule
  , foreignImplSuffixRule
  , curriedForeignImportRule
  , pointFreeRunFnRule
  , avoidUnsafeRule
  , explicitExportsRule
  , openImportRule
  , letAndWhereRule
  , moduleLengthRule
  , abbreviationCasingRule
  , useFieldAccessorRule
  , useLetForPureRule
  , discardedTraverseRule
  , useSumRule
  , booleanComparisonRule
  , useIdentityRule
  , redundantDoRule
  , redundantDollarRule
  , useMapInDoRule
  , useMaybeRule
  , useCatMaybesRule
  , useElemRule
  , useAnyFindRule
  , compareWithEmptyRule
  , useVoidLeftRule
  , useFoldRule
  , useFlipRule
  , useCompositionRule
  , booleanIfRule
  , arithmeticIdentityRule
  , filterFusionRule
  ]



-- | What purslint needs from the operating system, so the same CLI runs on Node and as a Go executable.
-- | `concurrently` may run its work at the same time, so that work must not log.
type Platform =
  { arguments :: Effect (Array String)
  , exit :: Int -> Effect Unit
  , fileExists :: String -> Effect Boolean
  , readTextFile :: String -> Effect String
  , writeTextFile :: String -> String -> Effect Unit
  , listDirectory :: String -> Effect (Array String)
  , isDirectory :: String -> Effect Boolean
  , concurrently :: (String -> Effect FileReport) -> Array String -> Aff (Array FileReport)
  -- | Closes the output with this summary in the platform's own way, such as a full progress
  -- | bar, and says whether it did; otherwise purslint prints a plain line.
  , conclude :: String -> Effect Boolean
  }

run :: Platform -> Aff Unit
run platform = do
  arguments <- platform.arguments # liftEffect
  maybeCli <- parseFlags platform arguments # liftEffect
  for_ maybeCli \cli ->
    if cli.listRules then listRules # liftEffect
    else if cli.initConfig then initConfig platform # liftEffect
    else if Array.null cli.paths then showUsage # liftEffect
    else if cli.fix then do
      reports <- checkFiles fixFile cli.paths
      let fixed = Array.length (Array.filter _.changed reports)
      concluded <- platform.conclude (show fixed <> " fixed") # liftEffect
      unless concluded do
        log (if fixed == 0 then "Nothing to fix in " <> files (Array.length reports) else "Fixed " <> show fixed <> " of " <> files (Array.length reports)) # liftEffect
    else do
      reports <- checkFiles lintFile cli.paths
      let totalWarnings = sum (_.warnings <$> reports)
      concluded <- platform.conclude (show totalWarnings <> " found") # liftEffect
      if totalWarnings > 0 then failWithTotal concluded totalWarnings # liftEffect
      else unless concluded (log ("No problems in " <> files (Array.length reports)) # liftEffect)
  where
  files count = show count <> if count == 1 then " file" else " files"

  failWithTotal concluded totalWarnings = do
    unless concluded do
      log ""
      log ("Total: " <> show totalWarnings <> " warning" <> if totalWarnings == 1 then "" else "s")
    platform.exit 1

  checkFiles check paths = do
    missing <- Array.filterA (map not <<< platform.fileExists) paths # liftEffect
    unless (Array.null missing) do
      for_ missing (\path -> log ("purslint: " <> path <> ": no such file or directory")) # liftEffect
      platform.exit 2 # liftEffect
    rules <- enabledRules platform # liftEffect
    files <- Array.concat <$> traverse (pursFilesAt platform) paths # liftEffect
    reports <- platform.concurrently (check platform rules) files
    for_ reports (traverse_ log <<< _.messages) # liftEffect
    pure reports

-- | What checking one file found: the lines to print for it, how many warnings it had, and
-- | whether `--fix` changed it.
type FileReport = { messages :: Array String, warnings :: Int, changed :: Boolean }

lintFile :: Platform -> Array Rule -> String -> Effect FileReport
lintFile platform rules filePath = do
  content <- platform.readTextFile filePath
  pure case runRules rules (SourceCode content) of
    Left err -> { messages: [ filePath <> ": " <> err ], warnings: 0, changed: false }
    Right (LintResult result) ->
      { messages: formatWarning filePath <$> result.warnings
      , warnings: Array.length result.warnings
      , changed: false
      }

fixFile :: Platform -> Array Rule -> String -> Effect FileReport
fixFile platform rules filePath = do
  content <- platform.readTextFile filePath
  case runRules rules (SourceCode content) of
    Left err -> pure { messages: [ filePath <> ": " <> err ], warnings: 0, changed: false }
    Right (LintResult r) -> do
      let fixedContent = fixSource rules content
      let warnings = Array.length r.warnings
      if fixedContent == content then pure { messages: [], warnings, changed: false }
      else do
        platform.writeTextFile filePath fixedContent
        pure { messages: [ filePath <> ": fixed " <> show warnings <> " issue(s)" ], warnings, changed: true }

enabledRules :: Platform -> Effect (Array Rule)
enabledRules platform = do
  config <- loadConfig platform
  pure (filterRules availableRules config)

loadConfig :: Platform -> Effect Config
loadConfig platform = do
  hasConfig <- platform.fileExists configFile
  if hasConfig then parseConfig <$> platform.readTextFile configFile
  else pure defaultConfig

-- | A file stands for itself; a directory for every .purs file below it, skipping hidden directories and node_modules.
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
    Just (Suggestion s) -> "\n" <> label <> aligned (unwrap s.replacement)

  label = "  Replace with: "

  -- A replacement's later lines are indented for where it goes in the file; here they
  -- line up under its first line instead.
  aligned text = do
    let lines = split (Pattern "\n") text
    let later = Array.filter ((_ /= "") <<< String.dropWhile (_ == ' ')) (Array.drop 1 lines)
    -- Indentation the later lines share up to the replacement's column: removing just that
    -- keeps their indentation relative to each other.
    let shared = foldl min w.range.start.column (map leadingSpaces later)
    joinWith ("\n" <> indentation (String.length label)) (Array.mapWithIndex (dedent shared) lines)

  dedent shared index line
    | index == 0 = line
    | otherwise = String.drop shared line

  leadingSpaces line = String.length (String.takeWhile (_ == ' ') line)

  indentation n = joinWith "" (Array.replicate n " ")

showUsage :: Effect Unit
showUsage = for_ usage log
  where
  usage =
    [ "purslint - a linter for PureScript (" <> show (Array.length allRules) <> " rules)"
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
