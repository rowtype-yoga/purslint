module Purslint.Plugin.React.HashCompletion
  ( hashCompletionProvider
  ) where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Aff (Aff, try)
import Effect.Class (liftEffect)
import Foreign (Foreign)
import Purslint.LSP.Types (CompletionItem, CompletionItemKind(..), CompletionProvider)
import Purslint.Plugin.React.CursorContext as CursorContext
import Purslint.Plugin.React.IDE as IDE
import Purslint.Plugin.React.TypeParser as TypeParser
import Unsafe.Coerce (unsafeCoerce)

hashCompletionProvider :: Effect (Maybe Int) -> CompletionProvider
hashCompletionProvider getPort =
  { triggerCharacters: [ "#" ]
  , provide: \content line char -> do
      let ctx = CursorContext.analyzeContext content line char
      case ctx.position of
        CursorContext.AfterHash -> handleAfterHash getPort content line char
        CursorContext.FunctionArg | ctx.isPiped -> handleAfterHash getPort content line char
        _ -> pure []
  }

handleAfterHash :: Effect (Maybe Int) -> String -> Int -> Int -> Aff (Array CompletionItem)
handleAfterHash getPort content line char = do
  mPort <- liftEffect getPort
  case mPort of
    Nothing -> pure []
    Just port -> do
      let targetIdent = findIdentBeforeHash content line char
      case targetIdent of
        Nothing -> pure []
        Just ident -> do
          typeResult <- try $ IDE.queryType port ident
          case typeResult of
            Left _ -> pure []
            Right typeResponse -> do
              let targetType = resolveTargetType typeResponse
              case targetType of
                Nothing -> pure []
                Just target -> do
                  let prefix = findPrefixAfterHash content line char
                  completionsResult <- try $ IDE.queryComplete port prefix
                  case completionsResult of
                    Left _ -> pure []
                    Right completionsResponse -> do
                      let candidates = extractCompletionEntries completionsResponse
                      let matching = Array.filter (matchesTarget target) candidates
                      pure $ map candidateToCompletion matching

resolveTargetType :: Foreign -> Maybe String
resolveTargetType response = do
  let entries = extractTypeEntries response
  entry <- Array.head entries
  let sig = TypeParser.parseFunctionSig entry.expandedType
  pure sig.returnType

matchesTarget :: String -> CompletionEntry -> Boolean
matchesTarget targetType entry = do
  let sig = TypeParser.parseFunctionSig entry.expandedType
  case Array.last sig.parameters of
    Nothing -> false
    Just lastParam -> TypeParser.normalizeType lastParam == TypeParser.normalizeType targetType

candidateToCompletion :: CompletionEntry -> CompletionItem
candidateToCompletion entry =
  { label: entry.identifier
  , kind: CompletionFunction
  , detail: Just entry.expandedType
  , documentation: if entry.documentation == "" then Nothing else Just entry.documentation
  , insertText: Just entry.identifier
  }

findIdentBeforeHash :: String -> Int -> Int -> Maybe String
findIdentBeforeHash content line char = do
  let lines = String.split (Pattern "\n") content
  currentLine <- Array.index lines line
  let beforeCursor = String.take char currentLine
  hashIdx <- lastIndexOf '#' beforeCursor
  let beforeHash = String.trim $ String.take hashIdx beforeCursor
  extractLastWord beforeHash

findPrefixAfterHash :: String -> Int -> Int -> String
findPrefixAfterHash content line char =
  case Array.index (String.split (Pattern "\n") content) line of
    Nothing -> ""
    Just currentLine -> do
      let beforeCursor = String.take char currentLine
      case lastIndexOf '#' beforeCursor of
        Nothing -> ""
        Just hashIdx -> do
          let afterHash = String.trim $ String.drop (hashIdx + 1) beforeCursor
          case extractLastWord afterHash of
            Nothing -> ""
            Just w -> w

extractLastWord :: String -> Maybe String
extractLastWord str = do
  let words = String.split (Pattern " ") str
  let nonEmpty = Array.filter (not <<< String.null) words
  Array.last nonEmpty

lastIndexOf :: Char -> String -> Maybe Int
lastIndexOf c str = go (String.length str - 1)
  where
  go idx
    | idx < 0 = Nothing
    | otherwise =
        case CodeUnits.charAt idx str of
          Just ch | ch == c -> Just idx
          _ -> go (idx - 1)

type TypeEntry = { identifier :: String, module :: String, expandedType :: String }

extractTypeEntries :: Foreign -> Array TypeEntry
extractTypeEntries response =
  let
    r = (unsafeCoerce response) :: { result :: Array TypeEntry, resultType :: String }
  in
    if r.resultType == "success" then r.result else []

type CompletionEntry =
  { identifier :: String
  , module :: String
  , expandedType :: String
  , documentation :: String
  , declarationType :: String
  }

extractCompletionEntries :: Foreign -> Array CompletionEntry
extractCompletionEntries response =
  let
    r = (unsafeCoerce response) :: { result :: Array CompletionEntry, resultType :: String }
  in
    if r.resultType == "success" then Array.filter (\e -> e.declarationType == "value") r.result
    else []
