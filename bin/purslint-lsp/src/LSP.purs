module Purslint.LSP
  ( main
  ) where

import Prelude

import Data.Array as Array
import Purslint.ImportFix (importInsertion)
import Data.Either (Either(..), isRight)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.Newtype (unwrap)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign (Foreign)
import LSP.Stdio as Stdio
import Purslint.Config (Config, defaultConfig, filterRules)
import Purslint.Plugin.Registry as Registry
import Purslint.Plugin.React as ReactPlugin
import Purslint.Plugin.YogaPostgres as YogaPostgresPlugin
import Purslint.LSP.Types (CompletionItemKind(..), SignatureHelp, SignatureHelpProvider, SignatureInformation, ParameterInformation)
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
import Purslint.Rules.UseFromMaybe (useFromMaybeRule)
import Purslint.Rules.UseFstSnd (useFstSndRule)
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
import Purslint.Rules.UseBindFlip (useBindFlipRule)
import Purslint.Rules.UseFor (useForRule)
import Purslint.Rules.RedundantGuard (redundantGuardRule)
import Purslint.Rules.UseComparing (useComparingRule)
import Purslint.Rules.UseOn (useOnRule)
import Purslint.Rules.UseFindMap (useFindMapRule)
import Purslint.Rules.UseLastReverse (useLastReverseRule)
import Purslint.Rules.RedundantReverse (redundantReverseRule)
import Purslint.Rules.UseMinimumSort (useMinimumSortRule)
import Purslint.Rules.UseBimap (useBimapRule)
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
import Purslint.Types (LintResult(..), LintWarning(..), RequiredImport, RuleId(..), Severity(..), SourceCode(..), Suggestion(..))
import Unsafe.Coerce (unsafeCoerce)
import Yoga.JSON as JSON
import Purslint.Plugin.React.PropIndex as PropIndex
import Purslint.Plugin.React.Indexer as Indexer
import Data.Posix (Pid(..))
import Effect.Aff (Aff, Fiber, launchAff_, try, forkAff, killFiber)
import Effect.Exception as Exception
import Node.EventEmitter as EventEmitter
import Node.Process as Process
import Node.Stream as Stream
import Effect.Aff as Aff
import Effect.Exception (error)
import Data.Time.Duration (Milliseconds(..), Seconds(..), fromDuration)
import Purslint.Plugin.React.IDE as IDE
import Effect.Class (liftEffect)

import Data.Foldable (foldMap, for_)
import Data.Traversable (traverse)
import Data.Tuple.Nested ((/\), type (/\))

allRules :: Array Rule
allRules =
  [ useTraverseRule
  , mapFusionRule
  , mapIdentityRule
  , notEqualRule
  , concatMapRule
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
  , useSequenceRule
  , useTraverseSequenceRule
  , redundantNotRule
  , useFstSndRule
  , useMapMaybeRule
  , useGuardMaybeRule
  , useMaybeMapRule
  , useApplicativeRule
  , useBindFlipRule
  , useForRule
  , redundantGuardRule
  , useComparingRule
  , useOnRule
  , useFindMapRule
  -- New rules
  , useLastReverseRule
  , redundantReverseRule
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
  , useTupleNestedRule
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

-- | Get enabled rules based on config
getEnabledRules :: Registry.PluginRegistry -> Config -> Array Rule
getEnabledRules reg config = do
  let pluginRules = Registry.getEnabledRules config.plugins reg
  filterRules (allRules <> pluginRules) config

-- | LSP server state
type LSPState =
  { config :: Config
  , documents :: Map String String
  , propsDb :: PropIndex.PropsStore
  , pscIdePort :: Maybe Int
  , registry :: Registry.PluginRegistry
  , portRef :: Ref (Maybe Int)
  , lintFiber :: Ref (Maybe (Fiber Unit))
  }

-- | Run an Aff action, guaranteeing the fallback runs on any error
safeAff :: Effect Unit -> Aff Unit -> Effect Unit
safeAff fallback action = launchAff_ do
  result <- try action
  case result of
    Left err -> liftEffect do
      Stdio.logMessage $ "safeAff error: " <> show err
      fallback
    Right _ -> pure unit

-- | Convert lint warning to LSP diagnostic (with fix data embedded)
warningToDiagnostic :: String -> LintWarning -> Foreign
warningToDiagnostic content (LintWarning w) =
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
  in
    case w.suggestion of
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
            , importEdits: importEdits content sug.requiredImports
            }
        }

-- | The imports a fix needs, as an edit that adds them after the last import. LSP applies
-- | every edit of a change against the original text, so it can go along with the fix's own.
importEdits :: String -> Array RequiredImport -> Array { range :: { start :: { line :: Int, character :: Int }, end :: { line :: Int, character :: Int } }, newText :: String }
importEdits content required = case importInsertion required content of
  Just { afterLine, lines } ->
    [ { range: { start: endOfLine afterLine, end: endOfLine afterLine }, newText: "\n" <> String.joinWith "\n" lines } ]
  Nothing -> []
  where
  -- LSP clamps a character past the end of the line to the line's end
  endOfLine line = { line, character: 100000 }

severityToLSP :: Severity -> Int
severityToLSP Error = 1
severityToLSP Warning = 2
-- Information, not LSP's Hint: editors draw a hint as a few dots at its start, an
-- information under the whole code it is about.
severityToLSP Hint = 3
severityToLSP Refactor = 4 -- Same as Hint, but filtered out

-- | Lint a document and return diagnostics (excludes Refactor severity)
lintDocument :: Registry.PluginRegistry -> Config -> String -> Array Foreign
lintDocument reg config content =
  let
    rules = getEnabledRules reg config
  in
    case runRules rules (SourceCode content) of
      Left _ -> []
      Right (LintResult result) ->
        map (warningToDiagnostic content) $ Array.filter (not <<< isRefactor) result.warnings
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
            { textDocumentSync: 1 -- Full sync
            , codeActionProvider: true
            , completionProvider:
                { triggerCharacters: [ "{", ",", "#", " ", "@", "\"" ]
                , resolveProvider: false
                }
            , signatureHelpProvider:
                { triggerCharacters: [ " " ]
                , retriggerCharacters: [ "(", ")", "}", ":" ]
                }
            , workspace:
                { workspaceFolders:
                    { supported: true
                    , changeNotifications: true
                    }
                }
            }
        , serverInfo:
            { name: "purslint-lsp"
            , version: "0.2.4"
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

mkErrorResponse :: Int -> Int -> String -> String
mkErrorResponse reqId code msg =
  Stdio.stringifyJSON $ unsafeCoerce
    { jsonrpc: "2.0"
    , id: reqId
    , error: { code, message: msg }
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
  if hasKey key obj then Just (unsafeCoerce (getKey key obj))
  else Nothing

getFieldInt :: String -> Foreign -> Maybe Int
getFieldInt key obj =
  if hasKey key obj then Just (unsafeCoerce (getKey key obj))
  else Nothing

getFieldObj :: String -> Foreign -> Maybe Foreign
getFieldObj key obj =
  if hasKey key obj then Just (getKey key obj)
  else Nothing

getFieldArr :: String -> Foreign -> Maybe (Array Foreign)
getFieldArr key obj =
  if hasKey key obj then Just (unsafeCoerce (getKey key obj))
  else Nothing

getFieldBool :: String -> Foreign -> Maybe Boolean
getFieldBool key obj =
  if hasKey key obj then Just (unsafeCoerce (getKey key obj))
  else Nothing

foreign import hasKey :: String -> Foreign -> Boolean
foreign import getKey :: String -> Foreign -> Foreign

-- | Parse settings to get disabled rules
-- | Expected format: { "purslint": { "disabledRules": ["RuleId1", "RuleId2"] } }
-- | Or: { "purslint.disabledRules": ["RuleId1", "RuleId2"] }
-- | Or: { "purslint.enabled": false } to disable all rules
parseSettings :: Registry.PluginRegistry -> Foreign -> Config
parseSettings reg settings =
  -- Try to get purslint.enabled first
  case getFieldObj "purslint" settings of
    Just purslintObj ->
      -- Check if all rules are disabled
      case getFieldBool "enabled" purslintObj of
        Just false ->
          { disabledRules: map (\r -> r.ruleId) (Registry.getAllRules reg), plugins: [ "yoga-react", "yoga-postgres" ], pluginOptions: Nothing } -- Disable all rules
        _ ->
          -- Get disabled rules list
          case getFieldArr "disabledRules" purslintObj of
            Just arr ->
              { disabledRules: Array.mapMaybe parseRuleId arr, plugins: [ "yoga-react", "yoga-postgres" ], pluginOptions: Nothing }
            Nothing -> defaultConfig
    Nothing ->
      -- Try flat format: purslint.disabledRules
      case getFieldArr "purslint.disabledRules" settings of
        Just arr ->
          { disabledRules: Array.mapMaybe parseRuleId arr, plugins: [ "yoga-react", "yoga-postgres" ], pluginOptions: Nothing }
        Nothing ->
          -- Try purslint.enabled
          case getFieldBool "purslint.enabled" settings of
            Just false ->
              { disabledRules: map (\r -> r.ruleId) (Registry.getAllRules reg), plugins: [ "yoga-react", "yoga-postgres" ], pluginOptions: Nothing }
            _ -> defaultConfig

  where
  parseRuleId :: Foreign -> Maybe RuleId
  parseRuleId f =
    -- Try to coerce to string
    let
      s = unsafeCoerce f :: String
    in
      if s == "" then Nothing else Just (RuleId s)

-- | Handle a single message
handleMessage :: Ref LSPState -> Foreign -> Effect Unit
handleMessage stateRef msg = do
  let method = fromMaybe "" (getField "method" msg)
  let reqId = fromMaybe 0 (getFieldInt "id" msg)

  Stdio.logMessage $ "Method: " <> method

  if method == "initialize" then do
    Stdio.logMessage "Handling initialize"
    case getFieldObj "params" msg of
      Just params -> do
        -- Monitor parent process
        case getFieldInt "processId" params of
          Just pid -> launchAff_ $ monitorParentProcess pid
          Nothing -> pure unit
        -- Parse initial settings from initializationOptions if present
        case getFieldObj "initializationOptions" params of
          Just options -> do
            state <- Ref.read stateRef
            let config = parseSettings state.registry options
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
  else if method == "textDocument/completion" then do
    handleCompletion stateRef msg reqId
  else if method == "textDocument/signatureHelp" then do
    handleSignatureHelp stateRef msg reqId
  else if method == "textDocument/codeAction" then do
    handleCodeAction stateRef msg reqId
  else if method == "$/cancelRequest" then
    pure unit
  else if method == "shutdown" then do
    Stdio.logMessage "Shutdown"
    Stdio.writeMessage $ mkResponse reqId
  else if method == "exit" then do
    Stdio.logMessage "Exit"
  else
    when (hasKey "id" msg) do
      Stdio.writeMessage $ mkErrorResponse reqId (-32601) ("Method not found: " <> method)

handleDidChangeConfiguration :: Ref LSPState -> Foreign -> Effect Unit
handleDidChangeConfiguration stateRef msg = do
  Stdio.logMessage "Configuration changed"
  case getFieldObj "params" msg of
    Nothing -> pure unit
    Just params ->
      case getFieldObj "settings" params of
        Nothing -> pure unit
        Just settings -> do
          state <- Ref.read stateRef
          let config = parseSettings state.registry settings
          Ref.modify_ (_ { config = config }) stateRef
          Stdio.logMessage $ "Config updated, disabled rules: " <> show (Array.length config.disabledRules)
          state' <- Ref.read stateRef
          for_ (Map.toUnfoldable state'.documents :: Array (String /\ String)) \(uri /\ text) ->
            debounceLint stateRef uri text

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
          Ref.modify_ (\s -> s { documents = Map.insert uri text s.documents }) stateRef
          debounceLint stateRef uri text
          triggerIndexing stateRef text

handleDidChange :: Ref LSPState -> Foreign -> Effect Unit
handleDidChange stateRef msg = do
  Stdio.logMessage "Document changed"
  case getFieldObj "params" msg of
    Nothing -> pure unit
    Just params -> do
      let
        uri = fromMaybe "" $ do
          textDoc <- getFieldObj "textDocument" params
          getField "uri" textDoc
      case getFieldArr "contentChanges" params of
        Nothing -> pure unit
        Just changes ->
          case Array.head changes of
            Nothing -> pure unit
            Just change -> do
              let text = fromMaybe "" (getField "text" change)
              Ref.modify_ (\s -> s { documents = Map.insert uri text s.documents }) stateRef
              debounceLint stateRef uri text

debounceLint :: Ref LSPState -> String -> String -> Effect Unit
debounceLint stateRef uri text = do
  state <- Ref.read stateRef
  prevFiber <- Ref.read state.lintFiber
  case prevFiber of
    Just fiber -> launchAff_ $ killFiber (error "debounce") fiber
    Nothing -> pure unit
  launchAff_ do
    fiber <- forkAff do
      Aff.delay (Milliseconds 200.0)
      liftEffect do
        s <- Ref.read stateRef
        -- Re-read latest document content in case it changed during debounce
        let latestText = fromMaybe text (Map.lookup uri s.documents)
        let diagnostics = lintDocument s.registry s.config latestText
        Stdio.writeMessage $ mkPublishDiagnostics uri diagnostics
    liftEffect $ Ref.write (Just fiber) state.lintFiber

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

triggerIndexing :: Ref LSPState -> String -> Effect Unit
triggerIndexing stateRef text = launchAff_ do
  state <- liftEffect $ Ref.read stateRef
  mPort <- liftEffect $ Ref.read state.portRef
  case mPort of
    Nothing -> liftEffect $ Stdio.logMessage "Indexing skipped: no psc-ide port yet"
    Just port -> do
      result <- try $ Indexer.indexFileImports state.propsDb port text
      case result of
        Left err -> liftEffect $ Stdio.logMessage $ "Indexing failed: " <> show err
        Right _ -> pure unit

handleCompletion :: Ref LSPState -> Foreign -> Int -> Effect Unit
handleCompletion stateRef msg reqId = do
  state <- Ref.read stateRef
  case getFieldObj "params" msg of
    Nothing -> Stdio.writeMessage $ mkCompletionResponse reqId []
    Just params -> do
      let
        uri = fromMaybe "" $ do
          textDoc <- getFieldObj "textDocument" params
          getField "uri" textDoc
      let
        line = fromMaybe 0 $ do
          pos <- getFieldObj "position" params
          getFieldInt "line" pos
      let
        char = fromMaybe 0 $ do
          pos <- getFieldObj "position" params
          getFieldInt "character" pos
      case Map.lookup uri state.documents of
        Nothing -> Stdio.writeMessage $ mkCompletionResponse reqId []
        Just content -> safeAff (Stdio.writeMessage $ mkCompletionResponse reqId []) do
          let providers = Registry.getCompletionProviders state.config.plugins state.registry
          completions <- foldMap (\p -> p.provide content line char) providers
          liftEffect $ Stdio.writeMessage $ mkCompletionResponse reqId completions

mkCompletionResponse :: Int -> Array { label :: String, kind :: CompletionItemKind, detail :: Maybe String, documentation :: Maybe String, insertText :: Maybe String } -> String
mkCompletionResponse reqId items =
  Stdio.stringifyJSON $ unsafeCoerce
    { jsonrpc: "2.0"
    , id: reqId
    , result: map completionToForeign items
    }

completionToForeign :: { label :: String, kind :: CompletionItemKind, detail :: Maybe String, documentation :: Maybe String, insertText :: Maybe String } -> Foreign
completionToForeign item =
  JSON.write
    { label: item.label
    , kind: completionItemKindToInt item.kind
    , detail: item.detail
    , documentation: item.documentation
    , insertText: item.insertText
    }

completionItemKindToInt :: CompletionItemKind -> Int
completionItemKindToInt CompletionField = 5
completionItemKindToInt CompletionFunction = 3
completionItemKindToInt CompletionVariable = 6
completionItemKindToInt CompletionKeyword = 14

handleSignatureHelp :: Ref LSPState -> Foreign -> Int -> Effect Unit
handleSignatureHelp stateRef msg reqId = do
  state <- Ref.read stateRef
  case getFieldObj "params" msg of
    Nothing -> Stdio.writeMessage $ mkSignatureHelpResponse reqId Nothing
    Just params -> do
      let
        uri = fromMaybe "" $ do
          textDoc <- getFieldObj "textDocument" params
          getField "uri" textDoc
      let
        line = fromMaybe 0 $ do
          pos <- getFieldObj "position" params
          getFieldInt "line" pos
      let
        char = fromMaybe 0 $ do
          pos <- getFieldObj "position" params
          getFieldInt "character" pos
      let
        triggerKind = fromMaybe 1 $ do
          ctx <- getFieldObj "context" params
          getFieldInt "triggerKind" ctx
        isRetrigger = triggerKind == 3
      case Map.lookup uri state.documents of
        Nothing -> Stdio.writeMessage $ mkSignatureHelpResponse reqId Nothing
        Just content -> do
          Stdio.logMessage $ "SignatureHelp: id=" <> show reqId <> " line=" <> show line <> " char=" <> show char <> " triggerKind=" <> show triggerKind
          safeAff (Stdio.writeMessage $ mkSignatureHelpResponse reqId Nothing) do
            let providers = Registry.getSignatureHelpProviders state.config.plugins state.registry
            result <- collectAllResults providers content line char
            liftEffect do
              let
                effective = case result of
                  Just _ -> result
                  Nothing | isRetrigger -> do
                    let activeSig = getFieldObj "context" params >>= getFieldObj "activeSignatureHelp"
                    activeSig >>= decodeSignatureHelp
                  Nothing -> Nothing
              Stdio.logMessage $ "SignatureHelp result: " <> case effective of
                Nothing -> "Nothing"
                Just _ -> "Just ..."
              Stdio.writeMessage $ mkSignatureHelpResponse reqId effective

decodeSignatureHelp :: Foreign -> Maybe SignatureHelp
decodeSignatureHelp obj = do
  sigs <- getFieldArr "signatures" obj
  decodedSigs <- traverse decodeSignatureInfo sigs
  activeSignature <- getFieldInt "activeSignature" obj
  activeParameter <- getFieldInt "activeParameter" obj
  pure { signatures: decodedSigs, activeSignature, activeParameter }

decodeSignatureInfo :: Foreign -> Maybe SignatureInformation
decodeSignatureInfo obj = do
  label <- getField "label" obj
  let
    documentation = do
      doc <- getFieldObj "documentation" obj
      kind <- getField "kind" doc
      value <- getField "value" doc
      pure { kind, value }
    parameters = case getFieldArr "parameters" obj of
      Nothing -> []
      Just ps -> Array.mapMaybe decodeParameterInfo ps
  pure { label, documentation, parameters }

decodeParameterInfo :: Foreign -> Maybe ParameterInformation
decodeParameterInfo obj = do
  label <- getField "label" obj
  let
    documentation = do
      doc <- getFieldObj "documentation" obj
      kind <- getField "kind" doc
      value <- getField "value" doc
      pure { kind, value }
  pure { label, documentation }

collectAllResults :: Array SignatureHelpProvider -> String -> Int -> Int -> Aff (Maybe SignatureHelp)
collectAllResults providers content line char = do
  results <- Array.catMaybes <$> traverse (\p -> p.provide content line char) providers
  case Array.head results of
    Nothing -> pure Nothing
    Just first -> pure $ Just first

mkSignatureHelpResponse :: Int -> Maybe SignatureHelp -> String
mkSignatureHelpResponse reqId Nothing =
  Stdio.stringifyJSON $ unsafeCoerce
    { jsonrpc: "2.0"
    , id: reqId
    , result: mkNull unit
    }
mkSignatureHelpResponse reqId (Just help) =
  Stdio.stringifyJSON $ unsafeCoerce
    { jsonrpc: "2.0"
    , id: reqId
    , result: JSON.write
        { signatures: map
            ( \sig -> JSON.write
                { label: sig.label
                , documentation: sig.documentation
                , parameters: map (\p -> JSON.write { label: p.label, documentation: p.documentation }) sig.parameters
                }
            )
            help.signatures
        , activeSignature: help.activeSignature
        , activeParameter: help.activeParameter
        }
    }

handleCodeAction :: Ref LSPState -> Foreign -> Int -> Effect Unit
handleCodeAction stateRef msg reqId = do
  Stdio.logMessage "Code action requested"
  state <- Ref.read stateRef
  case getFieldObj "params" msg of
    Nothing -> Stdio.writeMessage $ mkCodeActionResponse reqId []
    Just params -> do
      -- Get the document URI
      let
        uri = fromMaybe "" $ do
          textDoc <- getFieldObj "textDocument" params
          getField "uri" textDoc

      -- Get the requested range
      let requestedRange = getFieldObj "range" params

      -- Get diagnostics from the request context (for regular rules)
      let
        diagnostics = fromMaybe [] $ do
          context <- getFieldObj "context" params
          getFieldArr "diagnostics" context

      -- Convert diagnostics to code actions (quickfix + disable rule)
      let diagnosticActions = Array.concat $ map (diagnosticToCodeActions uri) diagnostics

      -- Get refactor actions from Refactor-severity rules
      let
        refactorActions = case Map.lookup uri state.documents of
          Nothing -> []
          Just content -> getRefactorActions state.registry state.config uri requestedRange content

      let actions = diagnosticActions <> refactorActions

      Stdio.logMessage $ "Returning " <> show (Array.length actions) <> " code actions"
      Stdio.writeMessage $ mkCodeActionResponse reqId actions

-- | Get code actions from Refactor-severity rules
getRefactorActions :: Registry.PluginRegistry -> Config -> String -> Maybe Foreign -> String -> Array Foreign
getRefactorActions reg config uri maybeRange content =
  let
    rules = getEnabledRules reg config
  in
    case runRules rules (SourceCode content) of
      Left _ -> []
      Right (LintResult result) ->
        let
          refactorWarnings = Array.filter isRefactor result.warnings
          inRangeWarnings = case maybeRange of
            Nothing -> refactorWarnings
            Just range -> Array.filter (warningInRange range) refactorWarnings
        in
          Array.mapMaybe (warningToRefactorAction uri content) inRangeWarnings
  where
  isRefactor (LintWarning w) = w.severity == Refactor

  warningInRange :: Foreign -> LintWarning -> Boolean
  warningInRange range (LintWarning w) =
    let
      startLine = fromMaybe 0 $ getFieldObj "start" range >>= getFieldInt "line"
      endLine = fromMaybe 0 $ getFieldObj "end" range >>= getFieldInt "line"
    in
      w.range.start.line <= endLine && w.range.end.line >= startLine

  warningToRefactorAction :: String -> String -> LintWarning -> Maybe Foreign
  warningToRefactorAction docUri text (LintWarning w) = do
    Suggestion sug <- w.suggestion
    let
      range =
        { start: { line: w.range.start.line, character: w.range.start.column }
        , end: { line: w.range.end.line, character: w.range.end.column }
        }
    pure $ mkRefactorAction (unwrap sug.description) docUri range (unwrap sug.replacement) (unsafeCoerce (importEdits text sug.requiredImports))

-- | Create a refactor code action (no associated diagnostic)
mkRefactorAction :: String -> String -> { start :: { line :: Int, character :: Int }, end :: { line :: Int, character :: Int } } -> String -> Array Foreign -> Foreign
mkRefactorAction title uri range newText extraEdits =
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
              , edits: [ unsafeCoerce { range: range, newText: newText } ] <> extraEdits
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
          if hasKey "replacement" dataField && hasKey "description" dataField then do
            replacement <- getField "replacement" dataField
            description <- getField "description" dataField
            range <- getFieldObj "range" diag
            pure $ mkCodeAction description uri range replacement (fromMaybe [] (getFieldArr "importEdits" dataField)) diag
          else Nothing

        -- Try to create disable rule action
        disableAction = do
          ruleId <- getField "ruleId" dataField
          pure $ mkDisableRuleAction ruleId diag
      in
        Array.catMaybes [ quickfixAction, disableAction ]

-- | Create a code action with a workspace edit
mkCodeAction :: String -> String -> Foreign -> String -> Array Foreign -> Foreign -> Foreign
mkCodeAction title uri range newText extraEdits diagnostic =
  unsafeCoerce
    { title: title
    , kind: "quickfix"
    , diagnostics: [ diagnostic ]
    , isPreferred: true
    , edit:
        { documentChanges:
            [ { textDocument:
                  { uri: uri
                  , version: mkNull unit
                  }
              , edits: [ unsafeCoerce { range: range, newText: newText } ] <> extraEdits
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
    , diagnostics: [ diagnostic ]
    , isPreferred: false
    , command:
        { title: "Disable rule " <> ruleId
        , command: "purslint.disableRule"
        , arguments: [ ruleId ]
        }
    }

-- | Main loop - event driven via Aff stdin reading
mainLoop :: (Aff (Maybe String)) -> Ref Boolean -> Ref LSPState -> Aff Unit
mainLoop readMessage initializedRef stateRef = do
  msgStr <- readMessage
  case msgStr of
    Nothing -> liftEffect do
      Stdio.logMessage "No message, exiting"
      Process.exit' 0
    Just str -> do
      case Stdio.parseJSON str of
        Nothing -> do
          liftEffect $ Stdio.logMessage "Failed to parse message"
          mainLoop readMessage initializedRef stateRef
        Just msg -> do
          let method = fromMaybe "" (getField "method" msg)
          let reqId = fromMaybe 0 (getFieldInt "id" msg)
          when (method == "initialize") $ liftEffect $ Ref.write true initializedRef
          liftEffect $ Stdio.logMessage $ ">> " <> method <> (if reqId > 0 then " #" <> show reqId else "")
          result <- try $ liftEffect $ handleMessage stateRef msg
          case result of
            Left err -> liftEffect do
              Stdio.logMessage $ "CRASH in handleMessage (" <> method <> "): " <> show err
              when (hasKey "id" msg) do
                Stdio.writeMessage $ mkErrorResponse reqId (-32603) ("Internal error: " <> show err)
            Right _ -> pure unit
          if method == "exit" then liftEffect do
            Stdio.logMessage "purslint-lsp exiting"
            Process.exit' 0
          else mainLoop readMessage initializedRef stateRef

exitOnSignal :: String -> Effect Unit
exitOnSignal signal = Process.process # EventEmitter.on_ (Process.mkSignalH' signal) do
  Stdio.logMessage $ "Received " <> signal <> ", exiting"
  Process.exit' 0

exitOnStdinClose :: Effect Unit
exitOnStdinClose = do
  let exit = Process.exit' 0
  Process.stdin # EventEmitter.on_ Stream.endH exit
  Process.stdin # EventEmitter.on_ Stream.closeH exit
  Process.stdin # EventEmitter.on_ Stream.errorH \_ -> exit

main :: Effect Unit
main = do
  Stdio.logMessage "purslint-lsp starting..."
  exitOnSignal "SIGTERM"
  exitOnSignal "SIGINT"
  exitOnStdinClose
  { readMessage } <- Stdio.mkStdinReader
  portRef <- Ref.new (Nothing :: Maybe Int)
  lintFiberRef <- Ref.new (Nothing :: Maybe (Fiber Unit))
  initializedRef <- Ref.new false
  let getPort = Ref.read portRef
  launchAff_ do
    -- Exit if no initialize message within 30 seconds
    void $ forkAff $ startupTimeout initializedRef
    db <- liftEffect $ PropIndex.mkStore
    reactPlugin <- liftEffect $ ReactPlugin.pluginWithDb db getPort
    let registry = Registry.mkRegistry [ reactPlugin, YogaPostgresPlugin.plugin ]
    stateRef <- liftEffect $ Ref.new { config: defaultConfig, documents: Map.empty, propsDb: db, pscIdePort: Nothing, registry, portRef, lintFiber: lintFiberRef }
    liftEffect $ void $ IDE.watchPscIdePort \mPort -> do
      old <- Ref.read portRef
      Ref.write mPort portRef
      when (old /= mPort) $ case mPort of
        Just p -> Stdio.logMessage $ "psc-ide port discovered: " <> show p
        Nothing -> Stdio.logMessage "psc-ide port file removed"
    mainLoop readMessage initializedRef stateRef

startupTimeout :: Ref Boolean -> Aff Unit
startupTimeout initializedRef = do
  Aff.delay (30.0 # Seconds # fromDuration)
  initialized <- liftEffect $ Ref.read initializedRef
  unless initialized $ liftEffect do
    Stdio.logMessage "No initialize message received within 30s, exiting"
    Process.exit' 1

monitorParentProcess :: Int -> Aff Unit
monitorParentProcess pid = do
  Aff.delay (5.0 # Seconds # fromDuration)
  alive <- liftEffect $ isRight <$> Exception.try (Process.killInt (Pid pid) 0)
  if alive then monitorParentProcess pid
  else liftEffect do
    Stdio.logMessage $ "Parent process " <> show pid <> " exited, shutting down"
    Process.exit' 0
