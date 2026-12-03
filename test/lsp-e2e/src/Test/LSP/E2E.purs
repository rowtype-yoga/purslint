module Test.LSP.E2E where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Effect.Aff (Aff, launchAff_, delay, try)
import Effect.Class (liftEffect)
import Effect.Console as Console
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign (Foreign)
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Test.LSP.Client (LSPClient, startLSP, request, notify, waitForNotification, waitForDiagnostics)
import Test.LSP.TCP (queryTcp)
import Node.Library.Execa (execa)
import Unsafe.Coerce (unsafeCoerce)

pscIdePort :: Int
pscIdePort = 9177

projectRoot :: String
projectRoot = "."

lspPath :: String
lspPath = projectRoot <> "/dist/purslint-lsp.js"

foreign import cwd :: Effect String

rootUri :: String
rootUri = unsafePerformEffect do
  dir <- cwd
  pure $ "file://" <> dir

testFileUri :: String
testFileUri = rootUri <> "/test-sig-help.purs"

preamble :: String
preamble = "module Test.SigHelp where\nimport Prelude\nfoo = "

-- Test infrastructure

type TestState = { passed :: Ref Int, failed :: Ref Int }

mkTestState :: Effect TestState
mkTestState = do
  passed <- Ref.new 0
  failed <- Ref.new 0
  pure { passed, failed }

test :: TestState -> String -> Aff Unit -> Aff Unit
test st name action = do
  result <- try action
  case result of
    Right _ -> do
      liftEffect $ Ref.modify_ (_ + 1) st.passed
      log $ "  ✓ " <> name
    Left err -> do
      liftEffect $ Ref.modify_ (_ + 1) st.failed
      log $ "  ✗ " <> name <> ": " <> show err

assert :: String -> Boolean -> Aff Unit
assert msg cond = unless cond $ throwErr msg

throwErr :: String -> Aff Unit
throwErr msg = liftEffect (throwException msg) *> pure unit

foreign import throwException :: String -> Effect Unit

-- JSON helpers

getField :: String -> Foreign -> Maybe String
getField key obj =
  if hasKeyImpl key obj then Just (unsafeCoerce (getKeyImpl key obj))
  else Nothing

getFieldObj :: String -> Foreign -> Maybe Foreign
getFieldObj key obj =
  if hasKeyImpl key obj then Just (getKeyImpl key obj)
  else Nothing

getFieldArr :: String -> Foreign -> Maybe (Array Foreign)
getFieldArr key obj =
  if hasKeyImpl key obj then Just (unsafeCoerce (getKeyImpl key obj))
  else Nothing

foreign import hasKeyImpl :: String -> Foreign -> Boolean
foreign import getKeyImpl :: String -> Foreign -> Foreign
foreign import jsonStringify :: Foreign -> String

-- LSP helpers

sigHelp :: LSPClient -> Int -> Int -> Maybe String -> Boolean -> Aff Foreign
sigHelp client line char triggerChar isRetrigger = do
  let
    triggerKind = case triggerChar of
      Just _ -> 2
      Nothing -> if isRetrigger then 3 else 1
    base = { triggerKind, isRetrigger }
    ctx = case triggerChar of
      Just tc -> mergeContext base tc
      Nothing -> unsafeCoerce base
  request client "textDocument/signatureHelp" $ unsafeCoerce
    { textDocument: { uri: testFileUri }
    , position: { line, character: char }
    , context: ctx
    }

completion :: LSPClient -> Int -> Int -> Maybe String -> Aff Foreign
completion client line char triggerChar = do
  let
    triggerKind = case triggerChar of
      Just _ -> 2
      Nothing -> 1
    base = { triggerKind }
    ctx = case triggerChar of
      Just tc -> mergeContext base tc
      Nothing -> unsafeCoerce base
  request client "textDocument/completion" $ unsafeCoerce
    { textDocument: { uri: testFileUri }
    , position: { line, character: char }
    , context: ctx
    }

foreign import mergeContext :: forall a. a -> String -> Foreign

didChange :: LSPClient -> String -> Aff Unit
didChange client text =
  notify client "textDocument/didChange" $ unsafeCoerce
    { textDocument: { uri: testFileUri, version: 999 }
    , contentChanges: [ { text } ]
    }

typeText :: LSPClient -> String -> Aff Int
typeText client typed = do
  didChange client (preamble <> typed)
  pure (String.length preamble + String.length typed)

getResult :: Foreign -> Maybe Foreign
getResult resp = getFieldObj "result" resp

getSigLabel :: Foreign -> Maybe String
getSigLabel resp = do
  result <- getResult resp
  sigs <- getFieldArr "signatures" result
  first <- Array.head sigs
  getField "label" first

isNullResult :: Foreign -> Boolean
isNullResult resp = case getResult resp of
  Nothing -> true
  Just r -> isNull r

foreign import isNull :: Foreign -> Boolean

-- Main

main :: Effect Unit
main = launchAff_ do
  st <- liftEffect mkTestState
  log "Starting LSP E2E tests...\n"

  -- Start psc-ide
  log "Starting psc-ide..."
  pscIde <- execa "purs"
    [ "ide"
    , "server"
    , "--output-directory"
    , "output-lsp"
    , "-p"
    , show pscIdePort
    , "--no-watch"
    , "src/**/*.purs"
    , "lib/**/*.purs"
    , ".spago/**/*.purs"
    ]
    (_ { cwd = Just projectRoot })
  delay (Milliseconds 3000.0)
  liftEffect $ FS.writeTextFile UTF8 (projectRoot <> "/.psc-ide-port") (show pscIdePort)

  -- Load modules
  log "Loading psc-ide modules..."
  loadResp <- queryTcp pscIdePort "{\"command\":\"load\",\"params\":{\"modules\":[],\"dependencies\":[]}}"
  assert ("psc-ide should load the modules, but answered: " <> loadResp) (String.contains (String.Pattern "success") loadResp)

  -- Start LSP
  log "Starting LSP...\n"
  client <- startLSP lspPath

  -- Initialize
  initResp <- request client "initialize" $ unsafeCoerce
    { processId: 1, rootUri: rootUri, capabilities: {} }
  assert "initialize returns capabilities" (not $ isNullResult initResp)
  notify client "initialized" (unsafeCoerce {})

  -- Open test file
  notify client "textDocument/didOpen" $ unsafeCoerce
    { textDocument:
        { uri: testFileUri
        , languageId: "purescript"
        , version: 1
        , text: preamble <> "map "
        }
    }
  delay (Milliseconds 1000.0)

  -- Signature help tests
  log "Signature Help:"

  test st "FunctionArg returns signature help for map" do
    resp <- sigHelp client 2 10 (Just " ") false
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  test st "FieldName shows parent (map) signature" do
    didChange client (preamble <> "map { ")
    resp <- sigHelp client 2 12 (Just " ") true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  test st "FieldName while typing shows parent (map) signature" do
    didChange client (preamble <> "map { onClick")
    resp <- sigHelp client 2 19 Nothing true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  test st "FieldValue returns parent (map) signature" do
    didChange client (preamble <> "map { onClick: ")
    resp <- sigHelp client 2 21 (Just " ") true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  test st "FunctionArg in field value returns show signature" do
    didChange client (preamble <> "map { onClick: show ")
    resp <- sigHelp client 2 26 (Just " ") true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains show" (maybe false (String.contains (String.Pattern "show")) label)
    assert "label does not contain map" (maybe true (not <<< String.contains (String.Pattern "map")) label)

  test st "unknown function returns null" do
    didChange client (preamble <> "unknownFn ")
    resp <- sigHelp client 2 16 (Just " ") false
    assert "result is null" (isNullResult resp)

  test st "unknown function in record returns null" do
    didChange client (preamble <> "unknownFn { ")
    resp <- sigHelp client 2 18 (Just " ") true
    assert "result is null" (isNullResult resp)

  -- Per-character typing simulation
  log "\nPer-character typing:"

  test st "typing 'map ' triggers signature help" do
    col <- typeText client "map "
    resp <- sigHelp client 2 col (Just " ") false
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  test st "typing '{' shows parent sig" do
    col <- typeText client "map {"
    resp <- sigHelp client 2 col Nothing true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  test st "typing '{ ' shows parent sig (FieldName)" do
    col <- typeText client "map { "
    resp <- sigHelp client 2 col (Just " ") true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  test st "typing '{ o' shows parent sig while typing field name" do
    col <- typeText client "map { o"
    resp <- sigHelp client 2 col Nothing true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  test st "typing '{ onClick:' transitions to FieldValue" do
    col <- typeText client "map { onClick:"
    resp <- sigHelp client 2 col (Just ":") true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  test st "typing '{ onClick: ' still shows map sig" do
    col <- typeText client "map { onClick: "
    resp <- sigHelp client 2 col (Just " ") true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  test st "typing '{ onClick: show ' shows show sig" do
    col <- typeText client "map { onClick: show "
    resp <- sigHelp client 2 col (Just " ") true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains show" (maybe false (String.contains (String.Pattern "show")) label)

  test st "typing ', ' after field goes back to FieldName (shows map sig)" do
    col <- typeText client "map { onClick: show, "
    resp <- sigHelp client 2 col (Just " ") true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  test st "typing '} ' closes record, back to map args" do
    col <- typeText client "map { onClick: show } "
    resp <- sigHelp client 2 col (Just " ") true
    assert "result not null" (not $ isNullResult resp)
    let label = getSigLabel resp
    assert "label contains map" (maybe false (String.contains (String.Pattern "map")) label)

  -- Diagnostics tests
  log "\nDiagnostics:"

  test st "didOpen produces diagnostics for map identity" do
    notify client "textDocument/didOpen" $ unsafeCoerce
      { textDocument:
          { uri: "file:///test/Diag.purs"
          , languageId: "purescript"
          , version: 1
          , text: "module Diag where\nimport Prelude\nx = map identity [1, 2, 3]\n"
          }
      }
    mParams <- waitForDiagnostics client "file:///test/Diag.purs"
    case mParams of
      Nothing -> throwErr "No diagnostics received"
      Just params -> do
        let diags = getFieldArr "diagnostics" params
        assert "has diagnostics" (maybe false (\d -> Array.length d > 0) diags)

  test st "codeAction returns fix for diagnostic" do
    resp <- request client "textDocument/codeAction" $ unsafeCoerce
      { textDocument: { uri: "file:///test/Diag.purs" }
      , range: { start: { line: 2, character: 0 }, end: { line: 2, character: 30 } }
      , context: { diagnostics: [] }
      }
    let result = getResult resp
    assert "has code actions" (maybe false (\r -> not $ isNull r) result)

  test st "multiple issues produce multiple diagnostics" do
    notify client "textDocument/didOpen" $ unsafeCoerce
      { textDocument:
          { uri: "file:///test/Multi.purs"
          , languageId: "purescript"
          , version: 1
          , text: "module Multi where\nimport Prelude\na = map identity [1]\nb = if true then true else false\n"
          }
      }
    mParams <- waitForDiagnostics client "file:///test/Multi.purs"
    case mParams of
      Nothing -> throwErr "No diagnostics received"
      Just params -> do
        let diags = getFieldArr "diagnostics" params
        assert "has multiple diagnostics" (maybe false (\d -> Array.length d > 1) diags)

  test st "clean document produces no diagnostics" do
    notify client "textDocument/didOpen" $ unsafeCoerce
      { textDocument:
          { uri: "file:///test/Clean.purs"
          , languageId: "purescript"
          , version: 1
          , text: "module Clean where\nimport Prelude\nx :: Int\nx = 42\n"
          }
      }
    mParams <- waitForDiagnostics client "file:///test/Clean.purs"
    case mParams of
      Nothing -> throwErr "No diagnostics received"
      Just params -> do
        let diags = getFieldArr "diagnostics" params
        assert "no diagnostics" (maybe true (\d -> Array.length d == 0) diags)

  test st "didChange updates diagnostics" do
    notify client "textDocument/didChange" $ unsafeCoerce
      { textDocument: { uri: "file:///test/Clean.purs", version: 2 }
      , contentChanges: [ { text: "module Clean where\nimport Prelude\nx = map identity [1]\n" } ]
      }
    mParams <- waitForDiagnostics client "file:///test/Clean.purs"
    case mParams of
      Nothing -> throwErr "No diagnostics received"
      Just params -> do
        let diags = getFieldArr "diagnostics" params
        assert "now has diagnostics" (maybe false (\d -> Array.length d > 0) diags)

  -- Protocol tests
  log "\nProtocol:"

  test st "shutdown succeeds" do
    resp <- request client "shutdown" $ unsafeCoerce {}
    assert "shutdown returns null" (isNullResult resp)

  -- Cleanup
  log ""
  notify client "exit" (unsafeCoerce {})
  delay (Milliseconds 200.0)
  client.kill
  void $ pscIde.killForced (Milliseconds 5000.0)

  -- Report
  passed <- liftEffect $ Ref.read st.passed
  failed <- liftEffect $ Ref.read st.failed
  log $ "Tests: " <> show passed <> "/" <> show (passed + failed) <> " passed"
  when (failed > 0) $ liftEffect exitFailure

log :: String -> Aff Unit
log msg = liftEffect $ Console.error msg

maybe :: forall a b. b -> (a -> b) -> Maybe a -> b
maybe default' f = case _ of
  Nothing -> default'
  Just a -> f a

foreign import exitFailure :: Effect Unit
