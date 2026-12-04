module Test.FixSafety.Main where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..), either, isLeft)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (un)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Class.Console (log)
import Effect.Exception (throw)
import Go.FilePath (FilePath(..))

import Go.IO.Async (pooledMapConcurrently)
import Go.IO.Internal as IO
import Go.OS (EnvName(..), EnvValue(..), ExitCode(..))
import Go.OS as OS
import PureScript.CST (RecoveredParserResult(..), parseModule)
import PureScript.CST.Errors (printParseError)
import Purslint.App (availableRules)
import Purslint.Rule (Rule)
import Purslint.Runner (fixSource, runOnModule, runRules, toVoidModule)
import Purslint.Types (LintResult(..), LintWarning(..), RuleId(..), SourceCode(..))

-- | Every fix purslint offers must leave code that still parses, and `--fix` must settle:
-- | running it again must change nothing. Checked against a corpus of real PureScript: every file
-- | under PURSLINT_CORPUS (colon separated, default lib:bin:test:fix-safety:.spago/p) that parses.
-- | Each rule is checked on its own core; any broken file or failed check exits with 1.
main :: Effect Unit
main = do
  roots <- corpusRoots
  paths <- Array.concat <$> traverse pursFilesUnder roots
  sources <- traverse readSource paths
  let corpus = Array.mapMaybe lintCleanly sources
  log ("Fixes of each rule, across " <> show (Array.length corpus) <> " corpus files")
  outcomes <- un IO.IO (pooledMapConcurrently (IO.IO <<< checkRule corpus) availableRules)
  let refusal = refusesBrokenModules
  for_ (Array.cons refusal outcomes) report
  let failed = Array.length (Array.filter failure (Array.cons refusal outcomes))
  let pending = Array.length (Array.filter isPending outcomes)
  log ("\n" <> show (Array.length outcomes + 1 - failed - pending) <> " passing, " <> show pending <> " pending, " <> show failed <> " failing")
  when (failed > 0) (OS.exit (ExitCode 1))
  where
  corpusRoots = maybe defaultRoots (String.split (Pattern ":") <<< un EnvValue) <$> OS.lookupEnv (EnvName "PURSLINT_CORPUS")
  defaultRoots = [ "lib", "bin", "test", "fix-safety", ".spago/p" ]
  readSource path = { path, source: _ } <$> (OS.readFile (FilePath path) >>= either (throw <<< show) pure)

-- | What checking one rule found.
data Outcome
  = Passed String
  | Pending String
  | Failed String String

report :: Outcome -> Effect Unit
report = case _ of
  Passed name -> log ("  ✓ " <> name)
  Pending name -> log ("  ~ " <> name)
  Failed name problems -> log ("  ✗ " <> name <> "\n" <> problems)

failure :: Outcome -> Boolean
failure = case _ of
  Failed _ _ -> true
  _ -> false

isPending :: Outcome -> Boolean
isPending = case _ of
  Pending _ -> true
  _ -> false

-- | A corpus file that parses, with what all rules together found in it.
type CorpusFile = { path :: String, source :: String, warnings :: Array LintWarning }

refusesBrokenModules :: Outcome
refusesBrokenModules =
  if isLeft (runRules availableRules (SourceCode moduleWithSyntaxError)) then Passed name
  else Failed name "    linted the pieces it recovered"
  where
  name = "refuses a module with syntax errors instead of linting the pieces it recovered"
  moduleWithSyntaxError = "module Broken where\n\nx = 1 +\n\ny = 2\n"

checkRule :: Array CorpusFile -> Rule -> Effect Outcome
checkRule corpus rule = do
  let files = corpus # Array.filter \file -> Array.any (isFrom rule) file.warnings
  let problems = Array.mapMaybe problemAfterFixing files
  pure
    if Array.null files then Pending (name <> ": no corpus file triggers it")
    else if Array.null problems then Passed (name <> " keeps " <> show (Array.length files) <> " file(s) parseable and settles")
    else Failed name ("    " <> show (Array.length problems) <> " file(s) broken:\n    " <> String.joinWith "\n    " (Array.take 10 problems))
  where
  name = un RuleId rule.ruleId

  problemAfterFixing file = do
    let fixed = fixWith rule file.source
    case parseErrorIn fixed of
      Just error -> Just (file.path <> ": no longer parses: " <> error)
      Nothing
        | fixWith rule fixed /= fixed -> Just (file.path <> ": still changes after ten passes")
        | otherwise -> Nothing

-- | Applies only this rule's fixes, as `--fix` would with only this rule enabled.
fixWith :: Rule -> String -> String
fixWith rule = fixSource [ rule ]

isFrom :: Rule -> LintWarning -> Boolean
isFrom rule (LintWarning warning) = warning.ruleId == rule.ruleId

lintCleanly :: { path :: String, source :: String } -> Maybe CorpusFile
lintCleanly { path, source } = case parseModule source of
  ParseSucceeded mod -> Just { path, source, warnings: (un LintResult (runOnModule availableRules (toVoidModule mod))).warnings }
  _ -> Nothing

parseErrorIn :: String -> Maybe String
parseErrorIn source = case parseModule source of
  ParseSucceeded _ -> Nothing
  ParseSucceededWithErrors _ errors -> Just (describeError (NEA.head errors))
  ParseFailed error -> Just (describeError error)
  where
  describeError { position, error } = show (position.line + 1) <> ":" <> show (position.column + 1) <> " " <> printParseError error

pursFilesUnder :: String -> Effect (Array String)
pursFilesUnder root = do
  info <- OS.stat (FilePath root)
  case info of
    Left _ -> pure []
    Right stats
      | OS.isDir stats -> do
          entries <- OS.readDir (FilePath root) >>= either (throw <<< show) pure
          let names = map (un FilePath <<< OS.entryName) entries
          Array.concat <$> traverse pursFilesUnder (map inRoot (Array.filter wanted names))
      | CodeUnits.takeRight 5 root == ".purs" -> pure [ root ]
      | otherwise -> pure []
  where
  inRoot entry = root <> "/" <> entry
  wanted entry = String.take 1 entry /= "." && entry /= "node_modules" && String.take 6 entry /= "output"
