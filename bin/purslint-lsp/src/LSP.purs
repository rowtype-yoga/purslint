module Purslint.LSP where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign (Foreign)
import LSP.Stdio as Stdio
import Purslint.Config (Config, defaultConfig, filterRules)
import Purslint.Plugin (Plugin)
import Purslint.Plugin.Registry as Registry
import Purslint.Plugin.React as ReactPlugin
import Purslint.Rule (Rule)
import Purslint.Rules.BooleanSimplify (booleanSimplifyRule)
import Purslint.Rules.CollapseLambdas (collapseLambdasRule)
import Purslint.Rules.ConcatMap (concatMapRule)
import Purslint.Rules.EtaReduce (etaReduceRule)
import Purslint.Rules.EtaReduceDecl (etaReduceDeclRule)
import Purslint.Rules.MapIdentity (mapIdentityRule)
import Purslint.Rules.FunctorLaw (functorLawRule)
import Purslint.Rules.LetToDo (letToDoRule)
import Purslint.Rules.LetToWhere (letToWhereRule)
import Purslint.Rules.MapFusion (mapFusionRule)
import Purslint.Rules.MonadLaw (monadLawRule)
import Purslint.Rules.MonoidIdentity (monoidIdentityRule)
import Purslint.Rules.NotEqual (notEqualRule)
import Purslint.Rules.RedundantBind (redundantBindRule)
import Purslint.Rules.RedundantFlip (redundantFlipRule)
import Purslint.Rules.RedundantIf (redundantIfRule)
import Purslint.Rules.RedundantNot (redundantNotRule)
import Purslint.Rules.UseAll (useAllRule)
import Purslint.Rules.UseAny (useAnyRule)
import Purslint.Rules.UseConst (useConstRule)
import Purslint.Rules.UseFold (useFoldRule)
import Purslint.Rules.UseFromMaybe (useFromMaybeRule)
import Purslint.Rules.UseFstSnd (useFstSndRule)
import Purslint.Rules.UseGuard (useGuardRule)
import Purslint.Rules.UseIsJust (useIsJustRule)
import Purslint.Rules.UseIsNothing (useIsNothingRule)
import Purslint.Rules.UseJoin (useJoinRule)
import Purslint.Rules.UseMinMax (useMinMaxRule)
import Purslint.Rules.UseNotElem (useNotElemRule)
import Purslint.Rules.UseNull (useNullRule)
import Purslint.Rules.UseSequence (useSequenceRule)
import Purslint.Rules.UseTraverse (useTraverseRule)
import Purslint.Rules.UseTraverseSequence (useTraverseSequenceRule)
import Purslint.Rules.UseUnless (useUnlessRule)
import Purslint.Rules.UseUnwrap (useUnwrapRule)
import Purslint.Rules.UseVoid (useVoidRule)
import Purslint.Rules.UseWhen (useWhenRule)
import Purslint.Rules.UseMapMaybe (useMapMaybeRule)
import Purslint.Rules.UseGuardMaybe (useGuardMaybeRule)
import Purslint.Rules.UseMaybeMap (useMaybeMapRule)
import Purslint.Rules.UseApplicative (useApplicativeRule)
import Purslint.Rules.UseApplyFlipped (useApplyFlippedRule)
import Purslint.Rules.UseBindFlip (useBindFlipRule)
import Purslint.Rules.UseFor (useForRule)
import Purslint.Rules.RedundantGuard (redundantGuardRule)
import Purslint.Rules.UseComparing (useComparingRule)
import Purslint.Rules.UseOn (useOnRule)
import Purslint.Rules.UseFindMap (useFindMapRule)
import Purslint.Rules.UseLastReverse (useLastReverseRule)
import Purslint.Rules.RedundantReverse (redundantReverseRule)
import Purslint.Rules.UseBreak (useBreakRule)
import Purslint.Rules.UseSpan (useSpanRule)
import Purslint.Rules.UseMinimumSort (useMinimumSortRule)
import Purslint.Rules.UseBimap (useBimapRule)
import Purslint.Rules.UseDollar (useDollarRule)
import Purslint.Rules.UseEitherMap (useEitherMapRule)
import Purslint.Rules.AlternativeLaw (alternativeLawRule)
import Purslint.Rules.EvaluateBool (evaluateBoolRule)
import Purslint.Rules.EvaluateConst (evaluateConstRule)
import Purslint.Rules.EvaluateEither (evaluateEitherRule)
import Purslint.Rules.EvaluateFst (evaluateFstRule)
import Purslint.Rules.UseOr (useOrRule)
import Purslint.Rules.UseAnd (useAndRule)
import Purslint.Rules.UseFoldMap (useFoldMapRule)
import Purslint.Rules.UseFoldMapId (useFoldMapIdRule)
import Purslint.Rules.WhenNot (whenNotRule)
import Purslint.Rules.UnlessNot (unlessNotRule)
import Purslint.Rules.UseZip (useZipRule)
import Purslint.Rules.UseReplicate (useReplicateRule)
import Purslint.Rules.UseUncurry (useUncurryRule)
import Purslint.Rules.RedundantNegate (redundantNegateRule)
import Purslint.Rules.UseFromJust (useFromJustRule)
import Purslint.Rules.UseHead (useHeadRule)
import Purslint.Rules.RedundantId (redundantIdRule)
import Purslint.Rules.NothingBind (nothingBindRule)
import Purslint.Rules.UseElemIndex (useElemIndexRule)
import Purslint.Rules.UseFoldBool (useFoldBoolRule)
import Purslint.Rules.UsePatternGuards (usePatternGuardsRule)
import Purslint.Rules.UseCaseOf (useCaseOfRule)
import Purslint.Rules.FlattenCase (flattenCaseRule)
import Purslint.Rules.RedundantParens (redundantParensRule)
import Purslint.Rules.UseTupleNested (useTupleNestedRule)
import Purslint.Runner (runRules)
import Purslint.Types (LintResult(..), LintWarning(..), RuleId(..), Severity(..), SourceCode(..), Suggestion(..))
import Unsafe.Coerce (unsafeCoerce)

-- | All available rules
-- | Available plugins
availablePlugins :: Array Plugin
availablePlugins = [ ReactPlugin.plugin ]

-- | Plugin registry
registry :: Registry.PluginRegistry
registry = Registry.mkRegistry availablePlugins
allRules :: Array Rule
allRules =
  [ useTraverseRule
  , mapFusionRule
  , mapIdentityRule
  , notEqualRule
  , concatMapRule
  , useGuardRule
  , etaReduceRule
  , etaReduceDeclRule
  , redundantBindRule
  , letToDoRule
  , letToWhereRule
  , redundantIfRule
  , functorLawRule
  , useUnwrapRule
  , useVoidRule
  , useJoinRule
  , useAnyRule
  , useAllRule
  , booleanSimplifyRule
  , collapseLambdasRule
  , useConstRule
  , useNullRule
  , useFromMaybeRule
  , useIsJustRule
  , useIsNothingRule
  , useWhenRule
  , useUnlessRule
  , redundantFlipRule
  , useNotElemRule
  , useMinMaxRule
  , monoidIdentityRule
  , useFoldRule
  , useSequenceRule
  , useTraverseSequenceRule
  , redundantNotRule
  , useFstSndRule
  , useMapMaybeRule
  , useGuardMaybeRule
  , useMaybeMapRule
  , useApplicativeRule
  , useApplyFlippedRule
  , useBindFlipRule
  , useForRule
  , redundantGuardRule
  , useComparingRule
  , useOnRule
  , useFindMapRule
  -- New rules
  , useLastReverseRule
  , redundantReverseRule
  , useBreakRule
  , useSpanRule
  , useMinimumSortRule
  , useBimapRule
  , useEitherMapRule
  , evaluateFstRule
  , evaluateBoolRule
  , evaluateEitherRule
  , evaluateConstRule
  , useOrRule
  , useAndRule
  , useFoldMapRule
  , useFoldMapIdRule
  , useFoldBoolRule
  , monadLawRule
  , alternativeLawRule
  , whenNotRule
  , unlessNotRule
  , useZipRule
  , useReplicateRule
  , useUncurryRule
  , redundantNegateRule
  , useFromJustRule
  , useHeadRule
  , redundantIdRule
  , nothingBindRule
  , useElemIndexRule
  , usePatternGuardsRule
  , useCaseOfRule
  , flattenCaseRule
  , redundantParensRule
  , useDollarRule
  , useTupleNestedRule
  ]

-- | Get enabled rules based on config
getEnabledRules :: Config -> Array Rule
getEnabledRules config = do
  let pluginRules = Registry.getEnabledRules config.plugins registry
  filterRules pluginRules config

-- | LSP server state
type LSPState =
  { config :: Config
  , documents :: Map String String  -- URI -> content
  }

-- | Convert lint warning to LSP diagnostic (with fix data embedded)
warningToDiagnostic :: LintWarning -> Foreign
warningToDiagnostic (LintWarning w) =
  let
    range =
      { start: { line: w.range.start.line, character: w.range.start.column }
      , end: { line: w.range.end.line, character: w.range.end.column }
      }
    base =
      { range: range
      , severity: severityToLSP w.severity
      , source: "purslint"
      , message: unwrap w.ruleId <> ": " <> unwrap w.message
      }
  in case w.suggestion of
    Nothing -> unsafeCoerce base
    Just (Suggestion sug) -> unsafeCoerce
      { range: range
      , severity: severityToLSP w.severity
      , source: "purslint"
      , message: unwrap w.ruleId <> ": " <> unwrap w.message
      , data:
          { hasFix: true
          , replacement: unwrap sug.replacement
          , description: unwrap sug.description
          , ruleId: unwrap w.ruleId
          }
      }

severityToLSP :: Severity -> Int
severityToLSP Error = 1
severityToLSP Warning = 2
severityToLSP Hint = 4
severityToLSP Refactor = 4  -- Same as Hint, but filtered out

-- | Lint a document and return diagnostics (excludes Refactor severity)
lintDocument :: Config -> String -> Array Foreign
lintDocument config content =
  let rules = getEnabledRules config
  in case runRules rules (SourceCode content) of
    Left _ -> []
    Right (LintResult result) -> 
      map warningToDiagnostic $ Array.filter (not <<< isRefactor) result.warnings
  where
  isRefactor (LintWarning w) = w.severity == Refactor

-- | Create a publishDiagnostics notification
mkPublishDiagnostics :: String -> Array Foreign -> String
mkPublishDiagnostics uri diagnostics =
  Stdio.stringifyJSON $ unsafeCoerce
    { jsonrpc: "2.0"
    , method: "textDocument/publishDiagnostics"
    , params:
        { uri: uri
        , diagnostics: diagnostics
        }
    }

-- | Create an initialize response with workspace configuration support
mkInitializeResponse :: Int -> String
mkInitializeResponse reqId =
  Stdio.stringifyJSON $ unsafeCoerce
    { jsonrpc: "2.0"
    , id: reqId
    , result:
        { capabilities:
            { textDocumentSync: 1  -- Full sync
            , codeActionProvider: true
            , workspace:
                { workspaceFolders:
                    { supported: true
                    , changeNotifications: true
                    }
                }
            }
        , serverInfo:
            { name: "purslint-lsp"
            , version: "0.1.0"
            }
        }
    }

-- | Create a simple response (null result)
mkResponse :: Int -> String
mkResponse reqId =
  Stdio.stringifyJSON $ unsafeCoerce
    { jsonrpc: "2.0"
    , id: reqId
    , result: mkNull unit
    }

-- | Create code action response
mkCodeActionResponse :: Int -> Array Foreign -> String
mkCodeActionResponse reqId actions =
  Stdio.stringifyJSON $ unsafeCoerce
    { jsonrpc: "2.0"
    , id: reqId
    , result: actions
    }

foreign import mkNull :: forall a. a -> Foreign

-- | Helper to get a string field from Foreign
getField :: String -> Foreign -> Maybe String
getField key obj = 
  if hasKey key obj 
    then Just (unsafeCoerce (getKey key obj))
    else Nothing

getFieldInt :: String -> Foreign -> Maybe Int
getFieldInt key obj = 
  if hasKey key obj 
    then Just (unsafeCoerce (getKey key obj))
    else Nothing

getFieldObj :: String -> Foreign -> Maybe Foreign
getFieldObj key obj = 
  if hasKey key obj 
    then Just (getKey key obj)
    else Nothing

getFieldArr :: String -> Foreign -> Maybe (Array Foreign)
getFieldArr key obj = 
  if hasKey key obj 
    then Just (unsafeCoerce (getKey key obj))
    else Nothing

getFieldBool :: String -> Foreign -> Maybe Boolean
getFieldBool key obj = 
  if hasKey key obj 
    then Just (unsafeCoerce (getKey key obj))
    else Nothing

foreign import hasKey :: String -> Foreign -> Boolean
foreign import getKey :: String -> Foreign -> Foreign

-- | Parse settings to get disabled rules
-- | Expected format: { "purslint": { "disabledRules": ["RuleId1", "RuleId2"] } }
-- | Or: { "purslint.disabledRules": ["RuleId1", "RuleId2"] }
-- | Or: { "purslint.enabled": false } to disable all rules
parseSettings :: Foreign -> Config
parseSettings settings =
  -- Try to get purslint.enabled first
  case getFieldObj "purslint" settings of
    Just purslintObj ->
      -- Check if all rules are disabled
      case getFieldBool "enabled" purslintObj of
        Just false -> 
          { disabledRules: map (\r -> r.ruleId) (Registry.getAllRules registry), plugins: [], pluginOptions: Nothing }  -- Disable all rules
        _ ->
          -- Get disabled rules list
          case getFieldArr "disabledRules" purslintObj of
            Just arr -> 
              { disabledRules: Array.mapMaybe parseRuleId arr, plugins: [], pluginOptions: Nothing }
            Nothing -> defaultConfig
    Nothing ->
      -- Try flat format: purslint.disabledRules
      case getFieldArr "purslint.disabledRules" settings of
        Just arr -> 
          { disabledRules: Array.mapMaybe parseRuleId arr, plugins: [], pluginOptions: Nothing }
        Nothing ->
          -- Try purslint.enabled
          case getFieldBool "purslint.enabled" settings of
            Just false -> 
              { disabledRules: map (\r -> r.ruleId) (Registry.getAllRules registry), plugins: [], pluginOptions: Nothing }
            _ -> defaultConfig

  where
  parseRuleId :: Foreign -> Maybe RuleId
  parseRuleId f = 
    -- Try to coerce to string
    let s = unsafeCoerce f :: String
    in if s == "" then Nothing else Just (RuleId s)

-- | Handle a single message
handleMessage :: Ref LSPState -> Foreign -> Effect Unit
handleMessage stateRef msg = do
  let method = fromMaybe "" (getField "method" msg)
  let reqId = fromMaybe 0 (getFieldInt "id" msg)
  
  Stdio.logMessage $ "Method: " <> method
  
  if method == "initialize" then do
    Stdio.logMessage "Handling initialize"
    -- Parse initial settings from initializationOptions if present
    case getFieldObj "params" msg of
      Just params -> 
        case getFieldObj "initializationOptions" params of
          Just options -> do
            let config = parseSettings options
            Ref.modify_ (_ { config = config }) stateRef
            Stdio.logMessage $ "Initial config loaded, disabled: " <> show (Array.length config.disabledRules)
          Nothing -> pure unit
      Nothing -> pure unit
    Stdio.writeMessage $ mkInitializeResponse reqId
  else if method == "initialized" then do
    Stdio.logMessage "Client initialized"
  else if method == "workspace/didChangeConfiguration" then do
    handleDidChangeConfiguration stateRef msg
  else if method == "textDocument/didOpen" then do
    handleDidOpen stateRef msg
  else if method == "textDocument/didChange" then do
    handleDidChange stateRef msg
  else if method == "textDocument/didClose" then do
    handleDidClose stateRef msg
  else if method == "textDocument/codeAction" then do
    handleCodeAction stateRef msg reqId
  else if method == "shutdown" then do
    Stdio.logMessage "Shutdown"
    Stdio.writeMessage $ mkResponse reqId
  else if method == "exit" then do
    Stdio.logMessage "Exit"
  else do
    Stdio.logMessage $ "Unknown method: " <> method

handleDidChangeConfiguration :: Ref LSPState -> Foreign -> Effect Unit
handleDidChangeConfiguration stateRef msg = do
  Stdio.logMessage "Configuration changed"
  case getFieldObj "params" msg of
    Nothing -> pure unit
    Just params ->
      case getFieldObj "settings" params of
        Nothing -> pure unit
        Just settings -> do
          let config = parseSettings settings
          Ref.modify_ (_ { config = config }) stateRef
          Stdio.logMessage $ "Config updated, disabled rules: " <> show (Array.length config.disabledRules)

handleDidOpen :: Ref LSPState -> Foreign -> Effect Unit
handleDidOpen stateRef msg = do
  Stdio.logMessage "Document opened"
  case getFieldObj "params" msg of
    Nothing -> pure unit
    Just params -> 
      case getFieldObj "textDocument" params of
        Nothing -> pure unit
        Just textDoc -> do
          let uri = fromMaybe "" (getField "uri" textDoc)
          let text = fromMaybe "" (getField "text" textDoc)
          -- Store document content
          Ref.modify_ (\s -> s { documents = Map.insert uri text s.documents }) stateRef
          state <- Ref.read stateRef
          let diagnostics = lintDocument state.config text
          Stdio.writeMessage $ mkPublishDiagnostics uri diagnostics

handleDidChange :: Ref LSPState -> Foreign -> Effect Unit
handleDidChange stateRef msg = do
  Stdio.logMessage "Document changed"
  case getFieldObj "params" msg of
    Nothing -> pure unit
    Just params -> do
      let uri = fromMaybe "" $ do
            textDoc <- getFieldObj "textDocument" params
            getField "uri" textDoc
      case getFieldArr "contentChanges" params of
        Nothing -> pure unit
        Just changes -> 
          case Array.head changes of
            Nothing -> pure unit
            Just change -> do
              let text = fromMaybe "" (getField "text" change)
              -- Update stored document content
              Ref.modify_ (\s -> s { documents = Map.insert uri text s.documents }) stateRef
              state <- Ref.read stateRef
              let diagnostics = lintDocument state.config text
              Stdio.writeMessage $ mkPublishDiagnostics uri diagnostics

handleDidClose :: Ref LSPState -> Foreign -> Effect Unit
handleDidClose stateRef msg = do
  Stdio.logMessage "Document closed"
  case getFieldObj "params" msg of
    Nothing -> pure unit
    Just params -> 
      case getFieldObj "textDocument" params of
        Nothing -> pure unit
        Just textDoc -> do
          let uri = fromMaybe "" (getField "uri" textDoc)
          -- Remove document from store
          Ref.modify_ (\s -> s { documents = Map.delete uri s.documents }) stateRef
          Stdio.writeMessage $ mkPublishDiagnostics uri []

handleCodeAction :: Ref LSPState -> Foreign -> Int -> Effect Unit
handleCodeAction stateRef msg reqId = do
  Stdio.logMessage "Code action requested"
  state <- Ref.read stateRef
  case getFieldObj "params" msg of
    Nothing -> Stdio.writeMessage $ mkCodeActionResponse reqId []
    Just params -> do
      -- Get the document URI
      let uri = fromMaybe "" $ do
            textDoc <- getFieldObj "textDocument" params
            getField "uri" textDoc
      
      -- Get the requested range
      let requestedRange = getFieldObj "range" params
      
      -- Get diagnostics from the request context (for regular rules)
      let diagnostics = fromMaybe [] $ do
            context <- getFieldObj "context" params
            getFieldArr "diagnostics" context
      
      -- Convert diagnostics to code actions (quickfix + disable rule)
      let diagnosticActions = Array.concat $ map (diagnosticToCodeActions uri) diagnostics
      
      -- Get refactor actions from Refactor-severity rules
      let refactorActions = case Map.lookup uri state.documents of
            Nothing -> []
            Just content -> getRefactorActions state.config uri requestedRange content
      
      let actions = diagnosticActions <> refactorActions
      
      Stdio.logMessage $ "Returning " <> show (Array.length actions) <> " code actions"
      Stdio.writeMessage $ mkCodeActionResponse reqId actions

-- | Get code actions from Refactor-severity rules
getRefactorActions :: Config -> String -> Maybe Foreign -> String -> Array Foreign
getRefactorActions config uri maybeRange content =
  let rules = getEnabledRules config
  in case runRules rules (SourceCode content) of
    Left _ -> []
    Right (LintResult result) ->
      let refactorWarnings = Array.filter isRefactor result.warnings
          inRangeWarnings = case maybeRange of
            Nothing -> refactorWarnings
            Just range -> Array.filter (warningInRange range) refactorWarnings
      in Array.mapMaybe (warningToRefactorAction uri) inRangeWarnings
  where
  isRefactor (LintWarning w) = w.severity == Refactor
  
  warningInRange :: Foreign -> LintWarning -> Boolean
  warningInRange range (LintWarning w) =
    let
      startLine = fromMaybe 0 $ getFieldObj "start" range >>= getFieldInt "line"
      endLine = fromMaybe 0 $ getFieldObj "end" range >>= getFieldInt "line"
    in
      w.range.start.line <= endLine && w.range.end.line >= startLine
  
  warningToRefactorAction :: String -> LintWarning -> Maybe Foreign
  warningToRefactorAction docUri (LintWarning w) = do
    Suggestion sug <- w.suggestion
    let range =
          { start: { line: w.range.start.line, character: w.range.start.column }
          , end: { line: w.range.end.line, character: w.range.end.column }
          }
    pure $ mkRefactorAction (unwrap sug.description) docUri range (unwrap sug.replacement)

-- | Create a refactor code action (no associated diagnostic)
mkRefactorAction :: String -> String -> { start :: { line :: Int, character :: Int }, end :: { line :: Int, character :: Int } } -> String -> Foreign
mkRefactorAction title uri range newText =
  unsafeCoerce
    { title: title
    , kind: "refactor.rewrite"
    , isPreferred: false
    , edit:
        { documentChanges:
            [ { textDocument: 
                  { uri: uri
                  , version: mkNull unit
                  }
              , edits: [{ range: range, newText: newText }]
              }
            ]
        }
    }

-- | Convert a diagnostic to code actions (quickfix + disable rule)
diagnosticToCodeActions :: String -> Foreign -> Array Foreign
diagnosticToCodeActions uri diag = 
  case getFieldObj "data" diag of
    Nothing -> []
    Just dataField ->
      let
        -- Try to create quickfix action
        quickfixAction = 
          if hasKey "replacement" dataField && hasKey "description" dataField
            then do
              replacement <- getField "replacement" dataField
              description <- getField "description" dataField
              range <- getFieldObj "range" diag
              pure $ mkCodeAction description uri range replacement diag
            else Nothing
        
        -- Try to create disable rule action  
        disableAction = do
          ruleId <- getField "ruleId" dataField
          pure $ mkDisableRuleAction ruleId diag
      in
        Array.catMaybes [quickfixAction, disableAction]

-- | Create a code action with a workspace edit
mkCodeAction :: String -> String -> Foreign -> String -> Foreign -> Foreign
mkCodeAction title uri range newText diagnostic =
  unsafeCoerce
    { title: title
    , kind: "quickfix"
    , diagnostics: [diagnostic]
    , isPreferred: true
    , edit:
        { documentChanges:
            [ { textDocument: 
                  { uri: uri
                  , version: mkNull unit
                  }
              , edits: [{ range: range, newText: newText }]
              }
            ]
        }
    }

-- | Create a "Disable rule" code action (uses a command the client can execute)
mkDisableRuleAction :: String -> Foreign -> Foreign
mkDisableRuleAction ruleId diagnostic =
  unsafeCoerce
    { title: "Disable rule: " <> ruleId
    , kind: "quickfix"
    , diagnostics: [diagnostic]
    , isPreferred: false
    , command:
        { title: "Disable rule " <> ruleId
        , command: "purslint.disableRule"
        , arguments: [ruleId]
        }
    }

-- | Main loop
mainLoop :: Ref LSPState -> Effect Unit
mainLoop stateRef = do
  msgStr <- Stdio.readMessage
  case msgStr of
    Nothing -> do
      Stdio.logMessage "No message, exiting"
    Just str -> do
      Stdio.logMessage $ "Got message: " <> str
      case Stdio.parseJSON str of
        Nothing -> do
          Stdio.logMessage "Failed to parse message"
          mainLoop stateRef
        Just msg -> do
          handleMessage stateRef msg
          -- Check if it was exit
          let method = fromMaybe "" (getField "method" msg)
          if method == "exit" 
            then pure unit
            else mainLoop stateRef

main :: Effect Unit
main = do
  Stdio.logMessage "purslint-lsp starting..."
  stateRef <- Ref.new { config: defaultConfig { plugins = ["yoga-react"] }, documents: Map.empty }
  mainLoop stateRef
  Stdio.logMessage "purslint-lsp exiting"
