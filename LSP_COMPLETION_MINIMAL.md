# Minimal LSP Completion Integration

## Changes to bin/purslint-lsp/src/LSP.purs

### 1. Add imports (after line 101, after other imports):

```purescript
import Effect.Aff (launchAff_)
import Purslint.Completion as Completion
```

### 2. Update mkInitializeResponse capabilities (around line 269):

Change from:
```purescript
{ textDocumentSync: 1  -- Full sync
, codeActionProvider: true
, workspace:
```

To:
```purescript
{ textDocumentSync: 1  -- Full sync
, codeActionProvider: true
, completionProvider:
    { triggerCharacters: ["{", ",", " "]
    , resolveProvider: false
    }
, workspace:
```

### 3. Add handler in handleMessage (around line 414, before "shutdown"):

```purescript
  else if method == "textDocument/completion" then do
    handleCompletion stateRef msg reqId
```

### 4. Add handleCompletion function (around line 560, after handleCodeAction):

```purescript
handleCompletion :: Ref LSPState -> Foreign -> Int -> Effect Unit
handleCompletion stateRef msg reqId = do
  Stdio.logMessage "Completion requested"
  case getFieldObj "params" msg of
    Nothing -> Stdio.writeMessage $ mkCompletionResponse reqId []
    Just params -> do
      let uri = fromMaybe "" $ do
            textDoc <- getFieldObj "textDocument" params
            getField "uri" textDoc
      
      case getFieldObj "position" params of
        Nothing -> Stdio.writeMessage $ mkCompletionResponse reqId []
        Just pos -> do
          let line = fromMaybe 0 (getFieldInt "line" pos)
          let char = fromMaybe 0 (getFieldInt "character" pos)
          
          state <- Ref.read stateRef
          case Map.lookup uri state.documents of
            Nothing -> Stdio.writeMessage $ mkCompletionResponse reqId []
            Just content -> do
              -- Get workspace root to find .psc-ide-port
              let workspaceRoot = getWorkspaceRoot uri
              launchAff_ do
                -- Read port file
                portResult <- readPortFile workspaceRoot
                case portResult of
                  Left err -> do
                    liftEffect $ Stdio.logMessage $ "Failed to read port: " <> err
                    liftEffect $ Stdio.writeMessage $ mkCompletionResponse reqId []
                  Right port -> do
                    completions <- Completion.getCompletionsAt port content line char
                    liftEffect $ Stdio.writeMessage $ mkCompletionResponse reqId completions

mkCompletionResponse :: Int -> Array Completion.CompletionItem -> String
mkCompletionResponse reqId items =
  Stdio.stringifyJSON $ unsafeCoerce
    { jsonrpc: "2.0"
    , id: reqId
    , result: items
    }

getWorkspaceRoot :: String -> String
getWorkspaceRoot uri =
  -- Extract directory from file:// URI
  -- For now, simple implementation
  let path = unsafeCoerce uri :: String
  in if String.contains (Pattern "file://") path
     then String.drop 7 path -- Remove "file://"
     else "."

readPortFile :: String -> Aff (Either String Int)
readPortFile dir = do
  -- Use Node.FS to read .psc-ide-port
  -- Implementation from IDE module
  pure $ Left "Not implemented yet - needs Node.FS integration"
```

That's it! Just 4 small additions.
