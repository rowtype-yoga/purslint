module Purslint.Plugin.React.SignatureHelp
  ( propsSignatureHelpProvider
  , functionSignatureHelpProvider
  , extractContext
  , extractFieldName
  , extractIdentifier
  ) where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.String.Regex (regex, replace) as Regex
import Data.String.Regex.Flags (global) as Regex
import Effect (Effect)
import Effect.Aff (Aff, try, forkAff, delay)
import Data.Time.Duration (Milliseconds(..))
import Effect.Class (liftEffect)
import Effect.Console as Console

import Foreign (Foreign, unsafeToForeign)
import Purslint.LSP.Types (MarkupContent, SignatureHelp, SignatureHelpProvider)
import Purslint.Plugin.React.Components as Components
import Purslint.Plugin.React.CursorContext as CursorContext
import Purslint.Plugin.React.DocParser as DocParser
import Purslint.Plugin.React.IDE as IDE
import Purslint.Plugin.React.Indexer as Indexer
import Purslint.Plugin.React.PropIndex as PropIndex
import Purslint.Plugin.React.TypeParser as TypeParser
import Effect.Ref (Ref)
import Effect.Ref as Ref

propsSignatureHelpProvider :: PropIndex.PropsStore -> SignatureHelpProvider
propsSignatureHelpProvider _db =
  { triggerCharacters: []
  , provide: \_content _line _char -> pure Nothing
  }

functionSignatureHelpProvider :: PropIndex.PropsStore -> Effect (Maybe Int) -> Effect SignatureHelpProvider
functionSignatureHelpProvider db getPort = do
  resolvedFieldsCache <- Ref.new { key: "", value: NotAsked }
  pure
    { triggerCharacters: [ " " ]
    , provide: \content line char -> do
        let ctx = CursorContext.analyzeContext content line char
        log $ "fnSigHelp: position=" <> show ctx.position <> " functionName=" <> show ctx.functionName <> " argIndex=" <> show ctx.argIndex
        let
          -- Inside a record argument, while typing a field's name or value, the function the
          -- record goes to keeps its signature on screen.
          lookupName = case ctx.position of
            CursorContext.FunctionArg -> ctx.functionName
            CursorContext.FieldName -> ctx.parentContext >>= _.functionName
            CursorContext.FieldValue -> ctx.parentContext >>= _.functionName
            _ -> Nothing
          effectiveCtx = case ctx.position of
            CursorContext.FunctionArg -> ctx
            _ -> case ctx.parentContext of
              Just parent -> ctx { functionName = parent.functionName, argIndex = parent.argIndex, position = CursorContext.FunctionArg }
              Nothing -> ctx
        case lookupName of
          Nothing -> pure Nothing
          Just name -> do
            port <- resolvePort getPort
            case port of
              Nothing -> do
                log "fnSigHelp: no port"
                pure Nothing
              Just p -> case ctx.position of
                CursorContext.FieldValue | Just fieldName <- ctx.fieldName -> do
                  log $ "fnSigHelp: FieldValue for field " <> fieldName <> " of " <> name
                  fieldHelp <- fieldTypeSigHelp p content name fieldName
                  case fieldHelp of
                    Just _ -> pure fieldHelp
                    Nothing -> queryAndBuild db resolvedFieldsCache p content name effectiveCtx
                _ -> do
                  primary <- queryAndBuild db resolvedFieldsCache p content name effectiveCtx
                  case primary of
                    Just _ -> pure primary
                    Nothing -> do
                      let fallbackName = ctx.parentContext >>= _.functionName
                      case fallbackName of
                        Just parentName | parentName /= name -> do
                          log $ "fnSigHelp: falling back to parent " <> parentName
                          let parentCtx = ctx { functionName = Just parentName, argIndex = fromMaybe 0 (map _.argIndex ctx.parentContext), position = CursorContext.FunctionArg }
                          queryAndBuild db resolvedFieldsCache p content parentName parentCtx
                        _ -> pure Nothing
    }

data RemoteData a = NotAsked | Loading | Ready a

type ResolvedFieldsCache = Ref { key :: String, value :: RemoteData (Maybe String) }

-- Convert TypeEntry to Foreign in psc-ide response format
typeEntryToForeign :: PropIndex.TypeEntry -> Foreign
typeEntryToForeign entry =
  unsafeToForeign
    { resultType: "success"
    , result:
        [ { identifier: entry.identifier
          , module: entry.module
          , expandedType: entry.expandedType
          , definedAt: entry.definedAt
          }
        ]
    }

queryAndBuild :: PropIndex.PropsStore -> ResolvedFieldsCache -> Int -> String -> String -> CursorContext.ContextResult -> Aff (Maybe SignatureHelp)
queryAndBuild db resolvedFieldsCache port content name ctx = do
  tStart <- liftEffect $ currentTimeMillis
  let imports = Indexer.parseImports content
  let mModule = Array.findMap (\i -> if i.identifier == name then Just i.moduleName else Nothing) imports
  t1 <- liftEffect $ currentTimeMillis
  log $ "fnSigHelp: name=" <> name <> " module=" <> show mModule <> " port=" <> show port <> " | parseImports=" <> show (t1 - tStart) <> "ms"

  -- NEW: Check type cache first
  cachedType <- case mModule of
    Just modName -> liftEffect $ PropIndex.lookupTypeInfo db name modName
    Nothing -> pure Nothing

  case cachedType of
    Just typeEntry -> do
      -- Use cached type, skip psc-ide query
      tCacheHit <- liftEffect $ currentTimeMillis
      log $ "⚡ Type cache HIT, skipping IDE query (" <> show (tCacheHit - t1) <> "ms)"
      let response = typeEntryToForeign typeEntry
      buildSignatureHelp db resolvedFieldsCache name mModule ctx response
    Nothing -> do
      -- Cache miss or stale, query psc-ide
      result <- try case mModule of
        Just modName -> IDE.queryTypeInModule port name modName
        Nothing -> IDE.queryType port name
      t2 <- liftEffect $ currentTimeMillis
      log $ "⏰ IDE query took: " <> show (t2 - t1) <> "ms"
      case result of
        Left err -> do
          log $ "fnSigHelp: query error: " <> show err
          pure Nothing
        Right response -> do
          let entries = IDE.extractPscIdeResult response :: Array PropIndex.TypeEntry
          log $ "fnSigHelp: " <> show (Array.length entries) <> " entries"

          -- NEW: Cache the result for next time
          case Array.head entries of
            Just entry -> liftEffect $ PropIndex.cacheTypeInfo entry db
            Nothing -> pure unit

          buildSignatureHelp db resolvedFieldsCache name mModule ctx response

fieldTypeSigHelp :: Int -> String -> String -> String -> Aff (Maybe SignatureHelp)
fieldTypeSigHelp port content parentName fieldName = do
  let imports = Indexer.parseImports content
  let mModule = Array.findMap (\i -> if i.identifier == parentName then Just i.moduleName else Nothing) imports
  result <- try case mModule of
    Just modName -> IDE.queryTypeInModule port parentName modName
    Nothing -> IDE.queryType port parentName
  case result of
    Left _ -> pure Nothing
    Right response -> do
      let entries = IDE.extractPscIdeResult response :: Array TypeEntry
      case Array.head entries of
        Nothing -> pure Nothing
        Just entry ->
          case Components.extractPropsFromExpandedType entry.expandedType of
            Left _ -> pure Nothing
            Right fields ->
              case Array.find (\f -> f.name == fieldName) fields of
                Nothing -> pure Nothing
                Just field -> do
                  let label = fieldName <> " :: " <> field.fieldType
                  pure $ Just
                    { signatures:
                        [ { label
                          , documentation: Nothing
                          , parameters: []
                          }
                        ]
                    , activeSignature: 0
                    , activeParameter: 0
                    }

resolvePort :: Effect (Maybe Int) -> Aff (Maybe Int)
resolvePort getPort = liftEffect getPort

buildSignatureHelp :: PropIndex.PropsStore -> ResolvedFieldsCache -> String -> Maybe String -> CursorContext.ContextResult -> Foreign -> Aff (Maybe SignatureHelp)
buildSignatureHelp db resolvedFieldsCache name _mModule ctx response = do
  startTime <- liftEffect $ currentTimeMillis
  let entries = IDE.extractPscIdeResult response :: Array TypeEntry
  t1 <- liftEffect $ currentTimeMillis
  log $ "🔍 extractTypeEntries: " <> show (t1 - startTime) <> "ms"

  case Array.head entries of
    Nothing -> pure Nothing
    Just entry -> do
      let sig = TypeParser.parseFunctionSig entry.expandedType
      t2 <- liftEffect $ currentTimeMillis
      log $ "📝 parseFunctionSig: " <> show (t2 - t1) <> "ms"

      case Array.length sig.parameters of
        0 -> pure Nothing
        _ -> do
          let visibleParams = if ctx.isPiped then Array.dropEnd 1 sig.parameters else sig.parameters
          let nVisible = Array.length visibleParams
          case nVisible of
            0 -> pure Nothing
            _ -> do
              if ctx.argIndex > nVisible then pure Nothing
              else do
                let prettyParams = map prettifyRecordParam visibleParams
                t2a <- liftEffect $ currentTimeMillis

                -- Check in-memory cache for resolved fields (keyed by expandedType)
                cached <- liftEffect $ Ref.read resolvedFieldsCache
                let cacheKey = entry.expandedType
                resolvedFields <- case cached of
                  { key, value: Ready v } | key == cacheKey -> do
                    log "⚡ resolvedFields: cache hit"
                    pure v
                  { key, value: Loading } | key == cacheKey -> do
                    log "⏳ resolvedFields: already loading"
                    pure Nothing
                  _ -> do
                    liftEffect $ Ref.write { key: cacheKey, value: Loading } resolvedFieldsCache
                    _ <- forkAff do
                      delay (Milliseconds 0.0)
                      let resolved = resolveRecordFields entry.expandedType
                      liftEffect $ Ref.write { key: cacheKey, value: Ready resolved } resolvedFieldsCache
                      log "📦 resolvedFields: cached in background"
                    pure Nothing

                let params = Array.mapWithIndex (paramWithDocs resolvedFields) prettyParams
                t3 <- liftEffect $ currentTimeMillis
                let sigLabel = name <> " :: " <> joinArrows prettyParams sig.returnType
                let activeParam = min ctx.argIndex (nVisible - 1)

                -- Try to get cached documentation (fast path)
                cacheStartTime <- liftEffect $ currentTimeMillis
                cachedDoc <- liftEffect $ PropIndex.lookupFunctionDoc db entry.identifier entry.module
                cacheEndTime <- liftEffect $ currentTimeMillis
                let cacheLookupMs = cacheEndTime - cacheStartTime

                docResult <- case cachedDoc of
                  Just doc -> do
                    -- Have cached doc, use it immediately
                    log $ "⚡ Cache HIT for " <> entry.identifier <> " (" <> show cacheLookupMs <> "ms)"
                    tFormatStart <- liftEffect $ currentTimeMillis
                    let examples = if String.null doc.examples then [] else String.split (Pattern "\n---\n") doc.examples
                    let formatted = DocParser.formatAsMarkdown { documentation: doc.documentation, examples }
                    tFormatEnd <- liftEffect $ currentTimeMillis
                    log $ "📝 formatAsMarkdown took: " <> show (tFormatEnd - tFormatStart) <> "ms"
                    pure if String.null formatted then Nothing else Just { kind: "markdown", value: formatted }
                  Nothing -> do
                    -- No cache, extract from source
                    log $ "❌ Cache MISS for " <> entry.identifier <> " (lookup took " <> show cacheLookupMs <> "ms)"
                    extractStartTime <- liftEffect $ currentTimeMillis
                    result <- try $ extractAndCacheDocumentation db entry
                    extractEndTime <- liftEffect $ currentTimeMillis
                    let extractMs = extractEndTime - extractStartTime
                    log $ "📄 Doc extraction took " <> show extractMs <> "ms"
                    case result of
                      Left err -> do
                        log $ "⚠️  Extraction failed: " <> show err
                        pure Nothing
                      Right markupContent -> pure markupContent

                t4 <- liftEffect $ currentTimeMillis
                let docMs = t4 - t3

                endTime <- liftEffect $ currentTimeMillis
                let totalMs = endTime - startTime
                let parseMs = t2 - t1
                let prettifyMs = t2a - t2
                let resolveMs = t3 - t2a

                log $ "⏱️  TIMING: total=" <> show totalMs <> "ms | extract=" <> show (t1 - startTime) <> "ms | parse=" <> show parseMs <> "ms | prettify=" <> show prettifyMs <> "ms | resolve=" <> show resolveMs <> "ms | doc=" <> show docMs <> "ms"
                log "🎯 About to return SignatureHelp"

                pure $ Just
                  { signatures:
                      [ { label: sigLabel
                        , documentation: docResult
                        , parameters: params
                        }
                      ]
                  , activeSignature: 0
                  , activeParameter: activeParam
                  }

joinArrows :: Array String -> String -> String
joinArrows params ret = String.joinWith " \x2192 " (params <> [ ret ])

prettifyRecordParam :: String -> String
prettifyRecordParam param = do
  let trimmed = String.trim param
  case Regex.regex "^Record\\s+(\\w+)$" Regex.global of
    Left _ -> param
    Right re -> do
      let replaced = Regex.replace re "{ | $1 }" trimmed
      if replaced == trimmed then param else replaced

resolveRecordFields :: String -> Maybe String
resolveRecordFields expandedType =
  case Components.extractPropsFromExpandedType expandedType of
    Left _ -> Nothing
    Right fields ->
      -- Don't expand huge records (> 5 fields) in signature help
      -- User can get completion when typing inside the record
      if Array.length fields > 5 then Just "{ ... }"
      else Just $ formatFields fields
  where
  formatFields fields = do
    let fieldStrs = map (\f -> f.name <> " :: " <> f.fieldType) fields
    "{ " <> String.joinWith ", " fieldStrs <> " }"

paramWithDocs :: Maybe String -> Int -> String -> { label :: String, documentation :: Maybe MarkupContent }
paramWithDocs resolvedFields _idx param =
  { label: param
  , documentation: case getParamDoc of
      Nothing -> Nothing
      Just doc -> Just { kind: "markdown", value: doc }
  }
  where
  isRecordParam p = String.contains (Pattern "{ |") p || String.contains (Pattern "Record ") p
  getParamDoc = if isRecordParam param then resolvedFields else Just param

type DefinedAt = { name :: String, start :: Array Int, end :: Array Int }

type TypeEntry =
  { identifier :: String
  , module :: String
  , expandedType :: String
  , definedAt :: DefinedAt
  }

type CursorContext = { identifier :: String, fieldName :: String }

extractContext :: String -> Int -> Int -> Maybe CursorContext
extractContext content line char = do
  let lines = String.split (Pattern "\n") content
  currentLine <- Array.index lines line
  let beforeCursor = String.take char currentLine
  fieldName <- extractFieldName beforeCursor
  identifier <- extractIdentifier beforeCursor
  pure { identifier, fieldName }

extractFieldName :: String -> Maybe String
extractFieldName beforeCursor = do
  colonIdx <- lastIndexOfChar ':' beforeCursor
  let beforeColon = String.trim $ String.take colonIdx beforeCursor
  extractLastWord beforeColon

extractIdentifier :: String -> Maybe String
extractIdentifier beforeCursor = do
  braceIdx <- lastIndexOfChar '{' beforeCursor
  let beforeBrace = String.trim $ String.take braceIdx beforeCursor
  extractLastWord beforeBrace

extractLastWord :: String -> Maybe String
extractLastWord str = do
  let words = String.split (Pattern " ") str
  let nonEmpty = Array.filter (not <<< String.null) words
  Array.last nonEmpty

lastIndexOfChar :: Char -> String -> Maybe Int
lastIndexOfChar c str = go (String.length str - 1)
  where
  go idx
    | idx < 0 = Nothing
    | otherwise =
        case CodeUnits.charAt idx str of
          Just ch | ch == c -> Just idx
          _ -> go (idx - 1)

-- | Extract documentation from source file and cache it (background task)
extractAndCacheDocumentation :: PropIndex.PropsStore -> TypeEntry -> Aff (Maybe MarkupContent)
extractAndCacheDocumentation db entry = do
  let filePath = entry.definedAt.name
  let moduleName = entry.module

  case Array.index entry.definedAt.start 0 of
    Nothing -> pure Nothing
    Just startLine ->
      case Array.index entry.definedAt.end 0 of
        Nothing -> pure Nothing
        Just endLine -> do
          doc <- liftEffect $ DocParser.extractDocumentation filePath startLine endLine
          let examplesStr = String.joinWith "\n---\n" doc.examples
          PropIndex.cacheFunctionDoc entry.identifier moduleName filePath doc.documentation examplesStr db # liftEffect
          let formatted = DocParser.formatAsMarkdown doc
          pure if String.null formatted then Nothing else Just { kind: "markdown", value: formatted }

log :: String -> Aff Unit
log msg = liftEffect $ Console.error $ "[purslint-sighelp] " <> msg

foreign import currentTimeMillis :: Effect Number
