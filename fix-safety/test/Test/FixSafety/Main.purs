module Test.FixSafety.Main where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (un)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Aff)
import Node.Encoding (Encoding(..))
import Node.FS.Stats as Stats
import Node.FS.Sync as FS
import Node.Path as Path
import Node.Process (lookupEnv)
import PureScript.CST (RecoveredParserResult(..), parseModule)
import PureScript.CST.Errors (printParseError)
import Purslint.App (availableRules)
import Purslint.Fix (applyAllFixes)
import Purslint.Rule (Rule)
import Purslint.Runner (runOnModule, runRules, toVoidModule)
import Purslint.Types (LintResult(..), LintWarning(..), RuleId(..), SourceCode(..))
import Test.Spec (Spec, describe, it, pending)
import Test.Spec.Assertions (fail, shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)

-- | Every fix purslint offers must leave code that still parses, and applying the fixes
-- | again must change nothing. Checked against a corpus of real PureScript: every file
-- | under PURSLINT_CORPUS (colon separated, default lib:bin:test:.spago/p) that parses.
main :: Effect Unit
main = do
  roots <- corpusRoots
  paths <- Array.concat <$> traverse pursFilesUnder roots
  sources <- traverse readSource paths
  runSpecAndExitProcess [ consoleReporter ] (fixSafety (Array.mapMaybe lintCleanly sources))
  where
  corpusRoots = maybe defaultRoots (String.split (Pattern ":")) <$> lookupEnv "PURSLINT_CORPUS"
  defaultRoots = [ "lib", "bin", "test", ".spago/p" ]
  readSource path = { path, source: _ } <$> FS.readTextFile UTF8 path

-- | A corpus file that parses, with what all rules together found in it.
type CorpusFile = { path :: String, source :: String, warnings :: Array LintWarning }

fixSafety :: Array CorpusFile -> Spec Unit
fixSafety corpus = do
  describe "Linting" do
    it "refuses a module with syntax errors instead of linting the pieces it recovered" do
      isLeft (runRules availableRules (SourceCode moduleWithSyntaxError)) `shouldEqual` true
  describe ("Fixes of each rule, across " <> show (Array.length corpus) <> " corpus files") do
    for_ availableRules \rule -> fixesOf rule (corpus # Array.filter (warnedBy rule))
  where
  moduleWithSyntaxError = "module Broken where\n\nx = 1 +\n\ny = 2\n"
  warnedBy rule file = Array.any (isFrom rule) file.warnings

fixesOf :: Rule -> Array CorpusFile -> Spec Unit
fixesOf rule files =
  if Array.null files then pending (name <> ": no corpus file triggers it")
  else it (name <> " keeps " <> show (Array.length files) <> " file(s) parseable and is stable") do
    problems <- later \_ -> Array.mapMaybe problemAfterFixing files
    unless (Array.null problems) do
      fail (show (Array.length problems) <> " file(s) broken:\n" <> String.joinWith "\n" (Array.take 10 problems))
  where
  name = un RuleId rule.ruleId

  problemAfterFixing file = do
    let fixed = fixWith rule file.source
    case parseErrorIn fixed of
      Just error -> Just (file.path <> ": no longer parses: " <> error)
      Nothing
        | fixWith rule fixed /= fixed -> Just (file.path <> ": a second pass changes it again")
        | otherwise -> Nothing

-- | Applies only this rule's fixes, as if it were the only rule enabled.
fixWith :: Rule -> String -> String
fixWith rule source = case parseModule source of
  ParseSucceeded mod -> applyAllFixes source (onlyFrom (runOnModule [ rule ] (toVoidModule mod)))
  _ -> source
  where
  onlyFrom (LintResult result) = LintResult result { warnings = Array.filter (isFrom rule) result.warnings }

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

-- | Runs the computation when the test runs, not when the spec is built.
later :: forall a. (Unit -> a) -> Aff a
later compute = pure unit <#> compute

pursFilesUnder :: String -> Effect (Array String)
pursFilesUnder root = do
  exists <- FS.exists root
  if not exists then pure []
  else do
    stats <- FS.stat root
    if Stats.isDirectory stats then Array.concat <$> (traverse pursFilesUnder <<< map inRoot <<< Array.filter wanted =<< FS.readdir root)
    else pure (if CodeUnits.takeRight 5 root == ".purs" then [ root ] else [])
  where
  inRoot entry = Path.concat [ root, entry ]
  wanted entry = String.take 1 entry /= "." && entry /= "node_modules" && String.take 6 entry /= "output"
