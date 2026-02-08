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
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.String.Regex (regex, replace) as Regex
import Data.String.Regex.Flags (global) as Regex
import Effect (Effect)
import Effect.Aff (Aff, launchAff_, try, forkAff, delay)
import Data.Time.Duration (Milliseconds(..))
import Effect.Class (liftEffect)
import Effect.Console as Console

import Foreign (Foreign)
import Purslint.LSP.Types (MarkupContent, SignatureHelp, SignatureHelpProvider)
import Purslint.Plugin.React.Components as Components
import Purslint.Plugin.React.CursorContext as CursorContext
import Purslint.Plugin.React.DocParser as DocParser
import Purslint.Plugin.React.IDE as IDE
import Purslint.Plugin.React.Indexer as Indexer
import Purslint.Plugin.React.PropIndex as PropIndex
import Purslint.Plugin.React.SQLite as SQLite
import Purslint.Plugin.React.TypeParser as TypeParser
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Unsafe.Coerce (unsafeCoerce)

propsSignatureHelpProvider :: SQLite.Database -> SignatureHelpProvider
propsSignatureHelpProvider db =
  { triggerCharacters: [ ":" ]
  , provide: \content line char ->
      case (CursorContext.analyzeContext content line char).position of
        CursorContext.FieldValue ->
          case extractContext content line char of
            Nothing -> pure Nothing
            Just ctx -> do
              result <- liftEffect $ PropIndex.lookupFieldType db ctx.identifier ctx.fieldName
              pure case result of
                Nothing -> Nothing
                Just fieldType -> Just
                  { signatures:
                      [ { label: ctx.fieldName <> " :: " <> fieldType
                        , documentation: Nothing
                        , parameters: [ { label: ctx.fieldName, documentation: Just { kind: "markdown", value: fieldType } } ]
                        }
                      ]
                  , activeSignature: 0
                  , activeParameter: 0
                  }
        _ -> pure Nothing
  }

functionSignatureHelpProvider :: SQLite.Database -> Effect (Maybe Int) -> Effect SignatureHelpProvider
functionSignatureHelpProvider db getPort = do
  resolvedFieldsCache <- Ref.new { key: "", value: NotAsked }
  pure
    { triggerCharacters: [ " " ]
    , provide: \content line char -> do
        let ctx = CursorContext.analyzeContext content line char
        case ctx.position of
          CursorContext.FunctionArg ->
            case ctx.functionName of
              Nothing -> pure Nothing
              Just name -> do
                port <- resolvePort getPort
                case port of
                  Nothing -> do
                    log "fnSigHelp: no port"
                    pure Nothing
                  Just p -> do
                    tStart <- liftEffect $ currentTimeMillis
                    let imports = Indexer.parseImports content
                    let mModule = Array.findMap (\i -> if i.identifier == name then Just i.moduleName else Nothing) imports
                    t1 <- liftEffect $ currentTimeMillis
                    log $ "fnSigHelp: name=" <> name <> " module=" <> show mModule <> " port=" <> show p <> " | parseImports=" <> show (t1 - tStart) <> "ms"

                    result <- try case mModule of
                      Just modName -> IDE.queryTypeInModule p name modName
                      Nothing -> IDE.queryType p name
                    t2 <- liftEffect $ currentTimeMillis
                    log $ "⏰ IDE query took: " <> show (t2 - t1) <> "ms"

                    case result of
                      Left err -> do
                        log $ "fnSigHelp: query error: " <> show err
                        pure Nothing
                      Right response -> do
                        let entries = extractTypeEntries response
                        log $ "fnSigHelp: " <> show (Array.length entries) <> " entries"
                        buildSignatureHelp db resolvedFieldsCache name mModule ctx response
          _ -> pure Nothing
    }

data RemoteData a = NotAsked | Loading | Ready a

type ResolvedFieldsCache = Ref { key :: String, value :: RemoteData (Maybe String) }

resolvePort :: Effect (Maybe Int) -> Aff (Maybe Int)
resolvePort getPort = do
  existing <- liftEffect getPort
  case existing of
    Just p -> pure (Just p)
    Nothing -> do
      result <- try IDE.readPscIdePort
      case result of
        Left _ -> pure Nothing
        Right p -> pure (Just p)

buildSignatureHelp :: SQLite.Database -> ResolvedFieldsCache -> String -> Maybe String -> CursorContext.ContextResult -> Foreign -> Aff (Maybe SignatureHelp)
buildSignatureHelp db resolvedFieldsCache name mModule ctx response = do
  startTime <- liftEffect $ currentTimeMillis
  let entries = extractTypeEntries response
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
              -- If all parameters are satisfied, don't show signature help
              if ctx.argIndex >= nVisible then pure Nothing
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
                let activeParam = ctx.argIndex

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

extractTypeEntries :: Foreign -> Array TypeEntry
extractTypeEntries response =
  let
    r = (unsafeCoerce response) :: { result :: Array TypeEntry, resultType :: String }
  in
    if r.resultType == "success" then r.result else []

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
extractAndCacheDocumentation :: SQLite.Database -> TypeEntry -> Aff (Maybe MarkupContent)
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
          liftEffect $ PropIndex.cacheFunctionDoc entry.identifier moduleName filePath doc.documentation examplesStr db
          let formatted = DocParser.formatAsMarkdown doc
          pure if String.null formatted then Nothing else Just { kind: "markdown", value: formatted }

log :: String -> Aff Unit
log msg = liftEffect $ Console.error $ "[purslint-sighelp] " <> msg

foreign import currentTimeMillis :: Effect Number
