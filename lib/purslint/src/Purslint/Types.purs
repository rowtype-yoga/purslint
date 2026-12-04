module Purslint.Types where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype)
import PureScript.CST.Types as CST

-- | A rule identifier like "UseTraverse" or "EtaReduce"
newtype RuleId = RuleId String

derive instance Newtype RuleId _
derive newtype instance Eq RuleId
derive newtype instance Ord RuleId
derive newtype instance Show RuleId

-- | Severity of a lint warning
-- | Refactor is special: it doesn't show diagnostics, only code actions
data Severity
  = Refactor
  | Hint
  | Warning
  | Error

derive instance Eq Severity
derive instance Ord Severity

instance Show Severity where
  show Refactor = "refactor"
  show Hint = "hint"
  show Warning = "warning"
  show Error = "error"

-- | Information about imports required for a suggestion
type RequiredImport =
  { moduleName :: String
  , importItem :: Maybe String
  , codeText :: Maybe String
  , qualifier :: Maybe String
  }

-- | A plain `import moduleName (item)` a fix needs.
-- | An import of the item from the module that the code being replaced took `existing`
-- | from, so a list's `mapMaybe` brings a list's `catMaybes`; from the default module where
-- | the module doesn't import `existing` by name.
importingAlongside :: Array { name :: String, moduleName :: String } -> String -> String -> String -> RequiredImport
importingAlongside origins existing defaultModule item =
  importing (maybe defaultModule _.moduleName (Array.find (\o -> o.name == existing) origins)) item

importing :: String -> String -> RequiredImport
importing moduleName item = { moduleName, importItem: Just item, codeText: Just item, qualifier: Nothing }

-- | A suggested replacement for the original code
newtype Suggestion = Suggestion
  { replacement :: ReplacementText
  , description :: SuggestionDescription
  , requiredImports :: Array RequiredImport
  }

derive instance Newtype Suggestion _

-- | The text to replace the original code with
newtype ReplacementText = ReplacementText String

derive instance Newtype ReplacementText _
derive newtype instance Eq ReplacementText
derive newtype instance Show ReplacementText

-- | Human-readable description of what the suggestion does
newtype SuggestionDescription = SuggestionDescription String

derive instance Newtype SuggestionDescription _
derive newtype instance Eq SuggestionDescription
derive newtype instance Show SuggestionDescription

-- | A message explaining why the lint rule triggered
newtype WarningMessage = WarningMessage String

derive instance Newtype WarningMessage _
derive newtype instance Eq WarningMessage
derive newtype instance Show WarningMessage

-- | A lint warning produced by a rule
newtype LintWarning = LintWarning
  { ruleId :: RuleId
  , message :: WarningMessage
  , range :: CST.SourceRange
  , severity :: Severity
  , suggestion :: Maybe Suggestion
  }

derive instance Newtype LintWarning _

-- | Result of running all lint rules on a module
newtype LintResult = LintResult
  { warnings :: Array LintWarning
  , moduleName :: CST.ModuleName
  }

derive instance Newtype LintResult _

-- | A file path to lint
newtype FilePath = FilePath String

derive instance Newtype FilePath _
derive newtype instance Eq FilePath
derive newtype instance Ord FilePath
derive newtype instance Show FilePath

-- | Source code content
newtype SourceCode = SourceCode String

derive instance Newtype SourceCode _
derive newtype instance Eq SourceCode
derive newtype instance Show SourceCode

-- | A warning that only points something out: no fix can say what the code should become.
notice :: String -> Severity -> String -> CST.SourceRange -> LintWarning
notice ruleId severity message range = LintWarning
  { ruleId: RuleId ruleId, message: WarningMessage message, range, severity, suggestion: Nothing }

-- | A warning with a fix that replaces the range.
fixable :: String -> Severity -> String -> CST.SourceRange -> String -> Array RequiredImport -> LintWarning
fixable ruleId severity message range replacement requiredImports = LintWarning
  { ruleId: RuleId ruleId
  , message: WarningMessage message
  , range
  , severity
  , suggestion: Just $ Suggestion
      { replacement: ReplacementText replacement
      , description: SuggestionDescription message
      , requiredImports
      }
  }
