module Test.PluginReact where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Ref as Ref
import Purslint.LSP.Types (CompletionItemKind(..), CompletionProvider)
import Purslint.Plugin.React.Completion as Completion
import Purslint.Plugin.React.Components as Components
import Purslint.Plugin.React.CursorContext as CursorContext
import Purslint.Plugin.React.PropIndex as PropIndex
import Purslint.Plugin.React.SignatureHelp as SignatureHelp
import Purslint.Plugin.React.TypeParser as TypeParser
import Test.Golden (GoldenResult(..), checkGolden, writeDiffReport)

type TestResult = { passed :: Boolean, name :: String, message :: String }

ok :: String -> TestResult
ok name = { passed: true, name, message: "OK" }

fail :: String -> String -> TestResult
fail name message = { passed: false, name, message }

assertEq :: forall a. Show a => Eq a => String -> a -> a -> TestResult
assertEq name expected actual =
  if expected == actual then ok name
  else fail name ("Expected " <> show expected <> ", got " <> show actual)

assertFieldCount :: String -> Either String (Array Components.RecordField) -> Int -> TestResult
assertFieldCount name result expected = case result of
  Right fields ->
    if Array.length fields == expected then ok name
    else fail name ("Expected " <> show expected <> " fields, got " <> show (Array.length fields))
  Left err -> fail name err

assertHasField :: String -> Either String (Array Components.RecordField) -> String -> TestResult
assertHasField name result fieldName = case result of
  Right fields ->
    if Array.any (\f -> f.name == fieldName) fields then ok name
    else fail name ("Missing field " <> fieldName)
  Left err -> fail name err

assertFieldType :: String -> Either String (Array Components.RecordField) -> String -> String -> TestResult
assertFieldType name result fieldName expectedType = case result of
  Right fields ->
    case Array.find (\f -> f.name == fieldName) fields of
      Just f ->
        if f.fieldType == expectedType then ok name
        else fail name ("Field " <> fieldName <> " type: expected " <> expectedType <> ", got " <> f.fieldType)
      Nothing -> fail name ("Missing field " <> fieldName)
  Left err -> fail name err

main :: Effect Unit
main = do
  log "Running purslint-plugin-react tests...\n"

  let
    results = cursorContextTests
      <> signatureHelpTests
      <> componentsTests
      <> typeParserTests

  let passed = Array.length $ Array.filter _.passed results
  let total = Array.length results
  let failures = Array.filter (not <<< _.passed) results

  when (Array.length failures > 0) do
    for_ failures (\r -> log ("  ✗ " <> r.name <> ": " <> r.message))
    log ""

  log $ "Tests: " <> show passed <> "/" <> show total <> " passed"

  log "\nRunning golden tests...\n"
  launchAff_ do
    goldenResults <- runGoldenTests
    let goldenPassed = Array.length $ Array.filter _.passed goldenResults
    let goldenTotal = Array.length goldenResults
    let goldenFailures = Array.filter (not <<< _.passed) goldenResults

    when (Array.length goldenFailures > 0) do
      liftEffect $ for_ goldenFailures (\r -> log ("  ✗ " <> r.name <> ": " <> r.message))

    log $ "Golden tests: " <> show goldenPassed <> "/" <> show goldenTotal <> " passed"

    let allPassed = Array.length failures == 0 && Array.length goldenFailures == 0
    when (not allPassed) do
      liftEffect exitFailure

  where

  for_ :: forall a. Array a -> (a -> Effect Unit) -> Effect Unit
  for_ arr f = void $ Array.foldRecM (\_ a -> f a) unit arr

  cursorContextTests :: Array TestResult
  cursorContextTests =
    [ assertEq "FieldName after {"
        CursorContext.FieldName
        (CursorContext.analyzeContext "button { " 0 9).position
    , assertEq "FieldValue after :"
        CursorContext.FieldValue
        (CursorContext.analyzeContext "button { className: " 0 20).position
    , assertEq "FieldName after ,"
        CursorContext.FieldName
        (CursorContext.analyzeContext "button { className: \"x\", " 0 25).position
    , assertEq "FunctionArg after identifier"
        CursorContext.FunctionArg
        (CursorContext.analyzeContext "foo = bar " 0 10).position
    , assertEq "FieldName in nested record"
        CursorContext.FieldName
        (CursorContext.analyzeContext "button { style: { " 0 18).position
    , assertEq "colon in string ignored"
        CursorContext.FieldName
        (CursorContext.analyzeContext "button { className: \"foo:\", " 0 28).position
    , assertEq "multiline FieldName"
        CursorContext.FieldName
        (CursorContext.analyzeContext "module Test where\nfoo = button\n  { " 2 4).position
    , assertEq "multiline FieldValue"
        CursorContext.FieldValue
        (CursorContext.analyzeContext "module Test where\nfoo = button { className: " 1 28).position
    , assertEq "FieldValue persists through lambda"
        CursorContext.FieldValue
        (CursorContext.analyzeContext "button { onClick: \\" 0 19).position
    , assertEq "FieldValue persists through expression"
        CursorContext.FieldValue
        (CursorContext.analyzeContext "button { className: \"hello\" <> " 0 32).position
    -- FunctionArg context
    , assertEq "FunctionArg functionName"
        (Just "bar")
        (CursorContext.analyzeContext "foo = bar " 0 10).functionName
    , assertEq "FunctionArg argIndex 0"
        0
        (CursorContext.analyzeContext "foo = bar " 0 10).argIndex
    , assertEq "FunctionArg argIndex 1"
        1
        (CursorContext.analyzeContext "foo = map show " 0 15).argIndex
    , assertEq "FunctionArg functionName map"
        (Just "map")
        (CursorContext.analyzeContext "foo = map show " 0 15).functionName
    -- AfterHash context
    , assertEq "AfterHash position"
        CursorContext.AfterHash
        (CursorContext.analyzeContext "foo = xs # " 0 11).position
    , assertEq "AfterHash isPiped"
        true
        (CursorContext.analyzeContext "foo = xs # " 0 11).isPiped
    , assertEq "FunctionArg after hash + ident"
        CursorContext.FunctionArg
        (CursorContext.analyzeContext "foo = xs # map " 0 15).position
    , assertEq "FunctionArg after hash functionName"
        (Just "map")
        (CursorContext.analyzeContext "foo = xs # map " 0 15).functionName
    , assertEq "FunctionArg after hash isPiped"
        true
        (CursorContext.analyzeContext "foo = xs # map " 0 15).isPiped
    , assertEq "FunctionArg after hash argIndex"
        0
        (CursorContext.analyzeContext "foo = xs # map " 0 15).argIndex
    , assertEq "FunctionArg after hash with arg"
        1
        (CursorContext.analyzeContext "foo = xs # map show " 0 20).argIndex
    -- Paren groups don't reset function context
    , assertEq "map (show) xs - functionName"
        (Just "map")
        (CursorContext.analyzeContext "foo = map (show) xs " 0 20).functionName
    , assertEq "map (show) xs - argIndex"
        2
        (CursorContext.analyzeContext "foo = map (show) xs " 0 20).argIndex
    , assertEq "f (g x) - functionName after )"
        (Just "f")
        (CursorContext.analyzeContext "foo = f (g x) " 0 14).functionName
    , assertEq "f (g x) - argIndex"
        1
        (CursorContext.analyzeContext "foo = f (g x) " 0 14).argIndex
    -- Operators reset context
    , assertEq "f $ g x - functionName"
        (Just "g")
        (CursorContext.analyzeContext "foo = f $ g x " 0 14).functionName
    , assertEq "f $ g x - argIndex"
        1
        (CursorContext.analyzeContext "foo = f $ g x " 0 14).argIndex
    , assertEq "show <$> - resets functionName"
        Nothing
        (CursorContext.analyzeContext "foo = show <$> " 0 15).functionName
    -- <#> pipe
    , assertEq "xs <#> map show - isPiped"
        true
        (CursorContext.analyzeContext "foo = xs <#> map show " 0 22).isPiped
    , assertEq "xs <#> map show - functionName"
        (Just "map")
        (CursorContext.analyzeContext "foo = xs <#> map show " 0 22).functionName
    , assertEq "xs <#> map show - argIndex"
        1
        (CursorContext.analyzeContext "foo = xs <#> map show " 0 22).argIndex
    -- Literals count as args
    , assertEq "map show \"hello\" - argIndex"
        2
        (CursorContext.analyzeContext "foo = map show \"hello\" " 0 23).argIndex
    , assertEq "add 1 2 - argIndex"
        2
        (CursorContext.analyzeContext "foo = add 1 2 " 0 14).argIndex
    -- All params supplied: context persists
    , assertEq "map show xs - still FunctionArg"
        CursorContext.FunctionArg
        (CursorContext.analyzeContext "foo = map show xs " 0 18).position
    , assertEq "map show xs - functionName still map"
        (Just "map")
        (CursorContext.analyzeContext "foo = map show xs " 0 18).functionName
    , assertEq "map show xs - argIndex 2"
        2
        (CursorContext.analyzeContext "foo = map show xs " 0 18).argIndex
    -- Array literals count as one arg
    , assertEq "f [1, 2] - argIndex"
        1
        (CursorContext.analyzeContext "foo = f [1, 2] " 0 15).argIndex
    -- Operators inside parens don't reset outer context
    , assertEq "f (x $ y) - functionName"
        (Just "f")
        (CursorContext.analyzeContext "foo = f (x $ y) " 0 16).functionName
    -- Function tracking inside record field values
    , assertEq "handler in field value - position"
        CursorContext.FunctionArg
        (CursorContext.analyzeContext "foo = span { onClick: handler " 0 30).position
    , assertEq "handler in field value - functionName"
        (Just "handler")
        (CursorContext.analyzeContext "foo = span { onClick: handler " 0 30).functionName
    , assertEq "handler in do $ context - position"
        CursorContext.FunctionArg
        (CursorContext.analyzeContext "module Test where\nfoo = do\n  pure $ span { onClick: handler " 2 36).position
    , assertEq "handler in do $ context - functionName"
        (Just "handler")
        (CursorContext.analyzeContext "module Test where\nfoo = do\n  pure $ span { onClick: handler " 2 36).functionName
    , assertEq "handler x in field value - argIndex"
        1
        (CursorContext.analyzeContext "foo = span { onClick: handler x " 0 32).argIndex
    , assertEq "comma resets field value function"
        CursorContext.FieldName
        (CursorContext.analyzeContext "foo = span { onClick: handler x, " 0 33).position
    -- Stack: function tracking inside parens
    , assertEq "f (map show) - inner functionName"
        (Just "map")
        (CursorContext.analyzeContext "foo = f (map show " 0 18).functionName
    , assertEq "f (map show) - inner argIndex"
        1
        (CursorContext.analyzeContext "foo = f (map show " 0 18).argIndex
    , assertEq "f (map show) xs - outer restored"
        (Just "f")
        (CursorContext.analyzeContext "foo = f (map show) xs " 0 22).functionName
    , assertEq "f (map show) xs - outer argIndex"
        2
        (CursorContext.analyzeContext "foo = f (map show) xs " 0 22).argIndex
    , assertEq "log (show |) - inner functionName"
        (Just "show")
        (CursorContext.analyzeContext "log (show " 0 10).functionName
    , assertEq "log (show |) - argIndex 0"
        0
        (CursorContext.analyzeContext "log (show " 0 10).argIndex
    -- Auto-inserted closing paren: cursor between parens
    , assertEq "log (show |) with close paren - functionName"
        (Just "show")
        (CursorContext.analyzeContext "log (show )" 0 10).functionName
    , assertEq "log (show x|) with close paren - argIndex"
        1
        (CursorContext.analyzeContext "log (show x)" 0 11).argIndex
    , assertEq "log (|) right after open paren - position"
        CursorContext.Other
        (CursorContext.analyzeContext "log ()" 0 5).position
    , assertEq "multiline log (show |) - functionName"
        (Just "show")
        (CursorContext.analyzeContext "module Foo where\nfoo = log (show )" 1 16).functionName
    , assertEq "multiline log (show |) - argIndex"
        0
        (CursorContext.analyzeContext "module Foo where\nfoo = log (show )" 1 16).argIndex
    -- Stack: function tracking inside array brackets
    , assertEq "[map show] - inner functionName"
        (Just "map")
        (CursorContext.analyzeContext "foo = [map show " 0 16).functionName
    , assertEq "f [1, 2] xs - outer restored"
        (Just "f")
        (CursorContext.analyzeContext "foo = f [1, 2] xs " 0 18).functionName
    -- Stack: record closes back to outer
    , assertEq "span { x: 1 } ys - outer restored"
        (Just "span")
        (CursorContext.analyzeContext "foo = span { x: 1 } ys " 0 23).functionName
    -- Signature help session: typing progression through span { onClick: handler }
    , assertEq "session: span | - FunctionArg"
        CursorContext.FunctionArg
        (CursorContext.analyzeContext "foo = span " 0 11).position
    , assertEq "session: span | - functionName=span"
        (Just "span")
        (CursorContext.analyzeContext "foo = span " 0 11).functionName
    , assertEq "session: span {| - FieldName"
        CursorContext.FieldName
        (CursorContext.analyzeContext "foo = span { " 0 13).position
    , assertEq "session: span {| - parentContext has span"
        (Just "span")
        ((CursorContext.analyzeContext "foo = span { " 0 13).parentContext >>= _.functionName)
    , assertEq "session: span { on| - FieldName"
        CursorContext.FieldName
        (CursorContext.analyzeContext "foo = span { on" 0 15).position
    , assertEq "session: span { onClick:| - FieldValue"
        CursorContext.FieldValue
        (CursorContext.analyzeContext "foo = span { onClick: " 0 22).position
    , assertEq "session: span { onClick:| - fieldName=onClick"
        (Just "onClick")
        (CursorContext.analyzeContext "foo = span { onClick: " 0 22).fieldName
    , assertEq "session: span { onClick:| - parentContext has span"
        (Just "span")
        ((CursorContext.analyzeContext "foo = span { onClick: " 0 22).parentContext >>= _.functionName)
    , assertEq "session: span { onClick: handler| - FunctionArg"
        CursorContext.FunctionArg
        (CursorContext.analyzeContext "foo = span { onClick: handler " 0 30).position
    , assertEq "session: span { onClick: handler| - functionName=handler"
        (Just "handler")
        (CursorContext.analyzeContext "foo = span { onClick: handler " 0 30).functionName
    , assertEq "session: span { onClick: handler x| - argIndex 1"
        1
        (CursorContext.analyzeContext "foo = span { onClick: handler x " 0 32).argIndex
    , assertEq "session: span { onClick: handler x,| - FieldName (comma resets)"
        CursorContext.FieldName
        (CursorContext.analyzeContext "foo = span { onClick: handler x, " 0 33).position
    , assertEq "session: span { onClick: handler x,| - fieldName Nothing"
        (Nothing :: Maybe String)
        (CursorContext.analyzeContext "foo = span { onClick: handler x, " 0 33).fieldName
    , assertEq "session: span { onClick: handler x, cls:| - FieldValue"
        CursorContext.FieldValue
        (CursorContext.analyzeContext "foo = span { onClick: handler x, cls: " 0 38).position
    ]

  signatureHelpTests :: Array TestResult
  signatureHelpTests =
    [ assertEq "extractContext simple"
        (Just { identifier: "button", fieldName: "className" })
        (SignatureHelp.extractContext "button { className: " 0 20)
    , assertEq "extractContext multi-field"
        (Just { identifier: "span", fieldName: "onClick" })
        (SignatureHelp.extractContext "span { className: \"foo\", onClick: " 0 34)
    , assertEq "extractContext no colon"
        (Nothing :: Maybe { identifier :: String, fieldName :: String })
        (SignatureHelp.extractContext "button { " 0 9)
    , assertEq "extractContext no brace"
        (Nothing :: Maybe { identifier :: String, fieldName :: String })
        (SignatureHelp.extractContext "className: " 0 11)
    , assertEq "extractContext multiline same line"
        (Just { identifier: "button", fieldName: "className" })
        (SignatureHelp.extractContext "module Test where\nimport Prelude\nfoo = button { className: " 2 27)
    , assertEq "extractFieldName before colon"
        (Just "className")
        (SignatureHelp.extractFieldName "  className: ")
    , assertEq "extractFieldName after comma"
        (Just "onClick")
        (SignatureHelp.extractFieldName "  className: \"foo\", onClick: ")
    , assertEq "extractIdentifier before brace"
        (Just "button")
        (SignatureHelp.extractIdentifier "button { className: ")
    , assertEq "extractIdentifier with spaces"
        (Just "div")
        (SignatureHelp.extractIdentifier "  div { style: ")
    ]

  componentsTests :: Array TestResult
  componentsTests = do
    let simpleRecord = Components.parseRecordType "{ foo :: String , bar :: Int }"
    let nestedRecord = Components.parseRecordType "{ inner :: { x :: Int } , outer :: String }"
    let quotedFields = Components.parseRecordType "{ \"aria-label\" :: String , className :: String }"
    let emptyRecord = Components.parseRecordType "{}"
    let simpleArrow = Components.extractPropsFromExpandedType "{ label :: String , count :: Int } → JSX"
    let
      constraintPattern = Components.extractPropsFromExpandedType
        "∀ (givenProps ∷ Row Type). CoerceReactProps @Type (Record givenProps) (Record nonDataProps) { onClick :: EffectFn1 SyntheticEvent Unit , className :: String , disabled :: Boolean } ⇒ Record givenProps → JSX"
    let
      nestedFieldTypes = Components.extractPropsFromExpandedType
        "{ dangerouslySetInnerHTML :: { __html :: String } , className :: String } ⇒ Record r → JSX"
    let
      realButton = Components.extractPropsFromExpandedType
        "∀ (givenProps ∷ Row Type) (nonDataProps ∷ Row Type) (kids ∷ Type). IsJSX kids ⇒ CoerceReactProps @Type (Record givenProps) (Record nonDataProps) { accessKey :: String , className :: String , dangerouslySetInnerHTML :: { __html :: String } , disabled :: Boolean , onClick :: EffectFn1 SyntheticEvent Unit , style :: CSS , tabIndex :: Int } ⇒ Record givenProps → kids → JSX"
    [ assertFieldCount "parseRecordType simple" simpleRecord 2
    , assertFieldType "parseRecordType simple foo" simpleRecord "foo" "String"
    , assertFieldType "parseRecordType simple bar" simpleRecord "bar" "Int"
    , assertFieldCount "parseRecordType nested" nestedRecord 2
    , assertFieldType "parseRecordType nested inner" nestedRecord "inner" "{ x :: Int }"
    , assertFieldCount "parseRecordType quoted fields" quotedFields 2
    , assertFieldCount "parseRecordType empty" emptyRecord 0
    , assertFieldCount "extractProps simple arrow" simpleArrow 2
    , assertFieldCount "extractProps constraint pattern" constraintPattern 3
    , assertHasField "extractProps has onClick" constraintPattern "onClick"
    , assertHasField "extractProps has className" constraintPattern "className"
    , assertHasField "extractProps has disabled" constraintPattern "disabled"
    , assertFieldCount "extractProps nested field types" nestedFieldTypes 2
    , assertFieldType "extractProps nested __html" nestedFieldTypes "dangerouslySetInnerHTML" "{ __html :: String }"
    , assertFieldCount "extractProps real button" realButton 7
    , assertHasField "extractProps real button accessKey" realButton "accessKey"
    , assertHasField "extractProps real button onClick" realButton "onClick"
    , assertHasField "extractProps real button style" realButton "style"
    ]

  typeParserTests :: Array TestResult
  typeParserTests = do
    let simple = TypeParser.parseFunctionSig "String \x2192 Int \x2192 Boolean"
    let mapSig = TypeParser.parseFunctionSig "\x2200 (@f \x2237 Type -> Type) (a \x2237 Type) (b \x2237 Type). Functor f \x21D2 (a \x2192 b) \x2192 f a \x2192 f b"
    let traverseSig = TypeParser.parseFunctionSig "\x2200 (m \x2237 Type -> Type) (f \x2237 Type -> Type) (a \x2237 Type) (b \x2237 Type). Applicative m \x21D2 Foldable f \x21D2 (a \x2192 m b) \x2192 f a \x2192 m Unit"
    let constSig = TypeParser.parseFunctionSig "Int"
    let reactSig = TypeParser.parseFunctionSig "\x2200 (givenProps \x2237 Row Type) (kids \x2237 Type). CoerceReactProps (Record givenProps) { onClick :: EffectFn1 SyntheticEvent Unit } \x21D2 Record givenProps \x2192 kids \x2192 JSX"
    let parenArrow = TypeParser.parseFunctionSig "(a \x2192 b) \x2192 Array a \x2192 Array b"
    [ assertEq "simple params count" 2 (Array.length simple.parameters)
    , assertEq "simple param 0" "String" (fromMaybe "" $ Array.index simple.parameters 0)
    , assertEq "simple param 1" "Int" (fromMaybe "" $ Array.index simple.parameters 1)
    , assertEq "simple return" "Boolean" simple.returnType
    , assertEq "map params count" 2 (Array.length mapSig.parameters)
    , assertEq "map param 0" "(a \x2192 b)" (fromMaybe "" $ Array.index mapSig.parameters 0)
    , assertEq "map param 1" "f a" (fromMaybe "" $ Array.index mapSig.parameters 1)
    , assertEq "map return" "f b" mapSig.returnType
    , assertEq "traverse_ params count" 2 (Array.length traverseSig.parameters)
    , assertEq "traverse_ param 0" "(a \x2192 m b)" (fromMaybe "" $ Array.index traverseSig.parameters 0)
    , assertEq "traverse_ param 1" "f a" (fromMaybe "" $ Array.index traverseSig.parameters 1)
    , assertEq "traverse_ return" "m Unit" traverseSig.returnType
    , assertEq "const params count" 0 (Array.length constSig.parameters)
    , assertEq "const return" "Int" constSig.returnType
    , assertEq "react params count" 2 (Array.length reactSig.parameters)
    , assertEq "react param 0" "Record givenProps" (fromMaybe "" $ Array.index reactSig.parameters 0)
    , assertEq "react param 1" "kids" (fromMaybe "" $ Array.index reactSig.parameters 1)
    , assertEq "react return" "JSX" reactSig.returnType
    , assertEq "paren arrow params count" 2 (Array.length parenArrow.parameters)
    , assertEq "paren arrow param 0" "(a \x2192 b)" (fromMaybe "" $ Array.index parenArrow.parameters 0)
    , assertEq "paren arrow param 1" "Array a" (fromMaybe "" $ Array.index parenArrow.parameters 1)
    , assertEq "paren arrow return" "Array b" parenArrow.returnType
    , assertEq "lastParamType map" (Just "f a") (TypeParser.lastParamType "\x2200 (@f \x2237 Type -> Type) (a \x2237 Type) (b \x2237 Type). Functor f \x21D2 (a \x2192 b) \x2192 f a \x2192 f b")
    , assertEq "matchesLastParam JSX" true (TypeParser.matchesLastParam "JSX" "Record r \x2192 JSX \x2192 JSX")
    , assertEq "matchesLastParam no match" false (TypeParser.matchesLastParam "JSX" "String \x2192 Int")
    ]

-- ============================================================================
-- Golden Tests
-- ============================================================================

goldenDir :: String
goldenDir = "lib/purslint-plugin-react/test/golden"

diffDir :: String
diffDir = "lib/purslint-plugin-react/test/diffs"

goldenCheck :: String -> String -> TestResult
goldenCheck _ _ = ok "placeholder"

serializeContext :: CursorContext.ContextResult -> String
serializeContext ctx = String.joinWith "\n"
  [ "position: " <> show ctx.position
  , "functionName: " <> show ctx.functionName
  , "fieldName: " <> show ctx.fieldName
  , "argIndex: " <> show ctx.argIndex
  , "isPiped: " <> show ctx.isPiped
  , "parentContext: " <> case ctx.parentContext of
      Nothing -> "Nothing"
      Just p -> "{ functionName: " <> show p.functionName <> ", argIndex: " <> show p.argIndex <> " }"
  ]

serializeCompletions :: Array { label :: String, kind :: String, detail :: Maybe String, insertText :: Maybe String } -> String
serializeCompletions items =
  if Array.length items == 0 then "(no completions)"
  else String.joinWith "\n" $ map serializeItem items
  where
  serializeItem item = String.joinWith "\n"
    [ "- label: " <> item.label
    , "  kind: " <> item.kind
    , "  detail: " <> show item.detail
    , "  insertText: " <> show item.insertText
    ]

serializeIdentifier :: Maybe String -> String
serializeIdentifier = case _ of
  Nothing -> "(no identifier)"
  Just id -> id

type CompletionScenario =
  { name :: String
  , source :: String
  , line :: Int
  , char :: Int
  , propsToCache :: Array { identifier :: String, fields :: Array { field_name :: String, field_type :: String } }
  }

completionScenarios :: Array CompletionScenario
completionScenarios =
  [ { name: "props-after-brace"
    , source: "foo = button { "
    , line: 0
    , char: 15
    , propsToCache:
        [ { identifier: "button"
          , fields:
              [ { field_name: "className", field_type: "String" }
              , { field_name: "disabled", field_type: "Boolean" }
              , { field_name: "onClick", field_type: "EffectFn1 SyntheticEvent Unit" }
              ]
          }
        ]
    }
  , { name: "props-after-comma"
    , source: "foo = button { className: \"x\", "
    , line: 0
    , char: 31
    , propsToCache:
        [ { identifier: "button"
          , fields:
              [ { field_name: "className", field_type: "String" }
              , { field_name: "disabled", field_type: "Boolean" }
              , { field_name: "onClick", field_type: "EffectFn1 SyntheticEvent Unit" }
              ]
          }
        ]
    }
  , { name: "no-props-unknown-component"
    , source: "foo = unknownThing { "
    , line: 0
    , char: 21
    , propsToCache: []
    }
  , { name: "no-completions-in-field-value"
    , source: "foo = button { className: "
    , line: 0
    , char: 26
    , propsToCache:
        [ { identifier: "button"
          , fields: [ { field_name: "className", field_type: "String" } ]
          }
        ]
    }
  , { name: "multiline-props"
    , source: "module Test where\nfoo = div\n  { "
    , line: 2
    , char: 4
    , propsToCache:
        [ { identifier: "div"
          , fields:
              [ { field_name: "className", field_type: "String" }
              , { field_name: "style", field_type: "CSS" }
              ]
          }
        ]
    }
  , { name: "identifier-extraction"
    , source: "foo = span { "
    , line: 0
    , char: 13
    , propsToCache:
        [ { identifier: "span"
          , fields: [ { field_name: "className", field_type: "String" } ]
          }
        ]
    }
  ]

runGoldenTests :: Aff (Array TestResult)
runGoldenTests = do
  let dirs = { goldenDir, diffDir }

  -- Golden tests for cursor context analysis
  contextResults <- Array.foldRecM
    ( \acc scenario -> do
        let ctx = CursorContext.analyzeContext scenario.source scenario.line scenario.char
        let actual = "source: " <> show scenario.source <> "\ncursor: line " <> show scenario.line <> ", char " <> show scenario.char <> "\n\n" <> serializeContext ctx
        result <- goldenCheckAff dirs ("context-" <> scenario.name) actual
        pure $ Array.snoc acc result
    )
    []
    completionScenarios

  -- Golden tests for identifier extraction
  identResults <- Array.foldRecM
    ( \acc scenario -> do
        let ident = Completion.extractIdentifierBeforeCursor scenario.source scenario.line scenario.char
        let actual = "source: " <> show scenario.source <> "\ncursor: line " <> show scenario.line <> ", char " <> show scenario.char <> "\n\nidentifier: " <> serializeIdentifier ident
        result <- goldenCheckAff dirs ("ident-" <> scenario.name) actual
        pure $ Array.snoc acc result
    )
    []
    completionScenarios

  -- Golden tests for completion output with cached props
  completionResults <- Array.foldRecM
    ( \acc scenario -> do
        propsRef <- liftEffect $ Ref.new Map.empty
        -- Populate the props cache
        liftEffect $ Array.foldRecM
          ( \_ entry ->
              Ref.modify_ (Map.insert entry.identifier entry.fields) propsRef
          )
          unit
          scenario.propsToCache

        let provider = mockCompletionProvider propsRef
        items <- provider.provide scenario.source scenario.line scenario.char
        let
          serialized = items # map \item ->
            { label: item.label
            , kind: showKind item.kind
            , detail: item.detail
            , insertText: item.insertText
            }
        let actual = "source: " <> show scenario.source <> "\ncursor: line " <> show scenario.line <> ", char " <> show scenario.char <> "\n\n" <> serializeCompletions serialized
        result <- goldenCheckAff dirs ("completion-" <> scenario.name) actual
        pure $ Array.snoc acc result
    )
    []
    completionScenarios

  pure $ contextResults <> identResults <> completionResults

  where
  showKind = case _ of
    CompletionField -> "Field"
    CompletionFunction -> "Function"
    CompletionVariable -> "Variable"
    CompletionKeyword -> "Keyword"

goldenCheckAff :: { goldenDir :: String, diffDir :: String } -> String -> String -> Aff TestResult
goldenCheckAff { goldenDir: gd, diffDir: dd } name actual = do
  result <- checkGolden { goldenDir: gd, testName: name, actual }
  case result of
    GoldenMatch -> pure $ ok ("golden: " <> name)
    GoldenNew { goldenPath } -> pure $ fail ("golden: " <> name) ("No golden file at " <> goldenPath <> ", run with UPDATE_GOLDEN=1")
    GoldenMismatch r -> do
      void $ writeDiffReport { outputDir: dd, testName: name, expected: r.expected, actual: r.actual }
      pure $ fail ("golden: " <> name) ("Mismatch - expected:\n" <> r.expected <> "\n\nactual:\n" <> r.actual)

foreign import exitFailure :: Effect Unit

-- A completion provider that uses an in-memory Ref instead of PropsStore+SQLite
mockCompletionProvider :: Ref.Ref (Map.Map String (Array PropIndex.PropRow)) -> CompletionProvider
mockCompletionProvider propsRef =
  { triggerCharacters: [ "{", "," ]
  , provide: \content line char -> do
      let ctx = CursorContext.analyzeContext content line char
      case ctx.position of
        CursorContext.FieldName ->
          let
            identifier = case ctx.parentContext >>= _.functionName of
              Just name -> Just name
              Nothing -> Completion.extractIdentifierBeforeCursor content line char
          in case identifier of
            Nothing -> pure []
            Just ident -> do
              fields <- liftEffect $ Ref.read propsRef <#> \m ->
                case Map.lookup ident m of
                  Nothing -> []
                  Just fs -> fs
              pure $ map fieldToCompletion fields
        _ -> pure []
  }
  where
  fieldToCompletion field =
    { label: field.field_name
    , kind: CompletionField
    , detail: Just field.field_type
    , documentation: Nothing
    , insertText: Just (field.field_name <> ": ")
    }
