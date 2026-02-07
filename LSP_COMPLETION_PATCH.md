# LSP Completion Feature - Changes Needed

## 1. Add imports to LSP.purs (after line 101)

```purescript
import Effect.Aff (launchAff_)
import Purslint.IDE as IDE
import Purslint.Components as Components
```

## 2. Update mkInitializeResponse (lines 260-283)

Change capabilities object to include completion:

```purescript
mkInitializeResponse :: Int -> String
mkInitializeResponse reqId =
  Stdio.stringifyJSON $ unsafeCoerce
    { jsonrpc: "2.0"
    , id: reqId
    , result:
        { capabilities:
            { textDocumentSync: 1
            , codeActionProvider: true
            , completionProvider:              -- ADD THIS
                { triggerCharacters: ["{", ",", " "]
                , resolveProvider: false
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
            , version: "0.1.0"
            }
        }
    }
```

## 3. Add completion handler to handleMessage (after line 414)

Add this before the "shutdown" check:

```purescript
  else if method == "textDocument/completion" then do
    handleCompletion stateRef msg reqId
```

## 4. Add handleCompletion function (after handleCodeAction, around line 560)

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
      
      let position = getFieldObj "position" params
      
      state <- Ref.read stateRef
      case Map.lookup uri state.documents of
        Nothing -> Stdio.writeMessage $ mkCompletionResponse reqId []
        Just content -> do
          -- Try to get completions
          launchAff_ do
            result <- getCompletionsForPosition content position
            liftEffect $ Stdio.writeMessage $ mkCompletionResponse reqId result

getCompletionsForPosition :: String -> Maybe Foreign -> Aff (Array CompletionItem)
getCompletionsForPosition content positionObj = do
  -- For now, return empty - full implementation needs:
  -- 1. Parse CST to find identifier at cursor
  -- 2. Query psc-ide for type
  -- 3. Parse record fields
  -- 4. Return completion items
  pure []

type CompletionItem =
  { label :: String
  , kind :: Int
  , detail :: Maybe String
  , insertText :: Maybe String
  }

mkCompletionResponse :: Int -> Array CompletionItem -> String
mkCompletionResponse reqId items =
  Stdio.stringifyJSON $ unsafeCoerce
    { jsonrpc: "2.0"
    , id: reqId
    , result: items
    }
```

## Implementation Status

- ✅ IDE.purs - psc-ide communication
- ✅ IDE.js - FFI bindings
- ✅ Components.purs - Record type parser
- ⏳ LSP.purs modifications - Need to apply above changes
- ⏳ Full completion logic - Need to connect pieces
- ⏳ Tests - Need to write integration tests

## Next Steps

1. Apply the LSP.purs changes above
2. Implement full `getCompletionsForPosition` logic
3. Test manually with VS Code
4. Add automated tests
