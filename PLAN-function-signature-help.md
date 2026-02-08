# Plan: Function Signature Help and Record Completion for Any Function

## Current State

Completion and signature help only work for pre-indexed React components:

```purescript
button { className: | }
         ^completion  ^signature help (field type)
```

Powered by SQLite cache populated at file-open time from psc-ide `expandedType`.

## Goal

Show **function signature help** for any function call, and **record field
completion** when an argument happens to be a record. Support both direct
application and `#` (apply-flipped / pipe).

## Examples

### Signature help (show type of current parameter)

```purescript
map |
-- signature: (a -> b) -> f a -> f b
--             ^^^^^^^ active parameter

map show |
-- signature: (a -> b) -> f a -> f b
--                         ^^^ active parameter

traverse_ |
-- signature: (a -> m b) -> f a -> m Unit
--             ^^^^^^^^^ active parameter

xs # map |
-- signature: (a -> b) -> f a -> f b   (first arg consumed by #)
--             ^^^^^^^ active parameter
```

### Record field completion (special case when param is a record)

```purescript
button { | }
-- completion: className, onClick, style, ...

css { | }
-- completion: padding, margin, display, ...

value # button { | }
-- same: className, onClick, style, ...

myConfig { | }
-- completion: host, port, retries, ...
```

### Both together

```purescript
button { onClick: | }
-- signature help: onClick :: EffectFn1 SyntheticEvent Unit
-- (this already works, extend to any function)
```

## Key Insight: On-Demand psc-ide Queries

Don't pre-index the world. Query psc-ide on demand when the user types.

When cursor is at `someFunction |`:
1. Extract `someFunction` from tokens
2. Query psc-ide: `{"command":"type","params":{"search":"someFunction","filters":[...]}}`
3. Parse the `expandedType` to get parameter types
4. Show signature help with active parameter highlighted
5. If current parameter is a record type, also offer field completion

psc-ide responds in ~5ms on a warm server. Cache results in SQLite.

## Type Parsing

psc-ide `expandedType` examples:

```
-- map
∀ (@f ∷ Type -> Type) (a ∷ Type) (b ∷ Type). Functor f ⇒ (a → b) → f a → f b
-- parameters: [(a → b), f a]  return: f b

-- button
∀ (givenProps ∷ Row Type) ... CoerceReactProps ... { onClick :: ... } ⇒ Record givenProps → kids → JSX
-- parameters: [Record givenProps, kids]  return: JSX
-- first param has concrete record fields from constraint

-- traverse_
∀ ... Applicative m ⇒ Foldable f ⇒ (a → m b) → f a → m Unit
-- parameters: [(a → m b), f a]  return: m Unit
```

Parsing strategy:
1. Skip `∀ ... .` (forall binder)
2. Skip `Constraint ⇒` sections
3. Split remaining on `→` respecting parens/braces
4. Last segment is return type, rest are parameters

We already have brace-matching logic in Components.purs. Extend to handle
parentheses and `→` splitting.

```purescript
type FunctionSig =
  { parameters :: Array { label :: String, paramType :: String }
  , returnType :: String
  }

parseFunctionType :: String -> FunctionSig
```

For a parameter like `Record givenProps` where constraints provide concrete
fields, extract those fields for record completion (existing logic).

## Active Parameter Tracking

### Direct application: `f a b |`

Count arguments supplied so far. Each non-operator token or group after the
function name is one argument:

```
map show |
    ^^^^ arg 0 consumed -> active = 1
```

Token walk counts arguments by tracking expressions at the right depth.
Simplified: count transitions from one expression to the next at the same
application depth.

### Pipe application: `x # f a |`

The `#` supplies the **last** argument. So for `xs # map |`:
- `map` has params `[(a → b), f a]`
- `#` supplies `f a` (the last param)
- Active parameter = 0 (first unsupplied param)

For `xs # map show |`:
- `#` supplies last param, `show` supplies first param
- All params supplied, active = none (or show return type)

## Implementation Steps

### Step 1: Parse function signatures from expandedType

New module `Purslint.Plugin.React.TypeParser` (or extend Components.purs):

```purescript
type FunctionSig =
  { constraints :: Array String
  , parameters :: Array String  -- each is a type expression
  , returnType :: String
  }

parseFunctionSig :: String -> FunctionSig
```

Logic:
- Strip `∀ (vars). ` prefix
- Collect `Constraint ⇒` prefixes
- Split on top-level `→` (not inside parens/braces)
- Last = return type, rest = parameters

### Step 2: Enrich CursorContext with function context

`analyzeContext` returns richer info:

```purescript
type ContextResult =
  { position :: CursorPosition    -- FieldName | FieldValue | FunctionArg | Other
  , identifier :: Maybe String    -- function being called
  , fieldName :: Maybe String     -- for FieldValue: field before :
  , argIndex :: Int               -- which argument position (0-based)
  , isPiped :: Boolean            -- called via #
  }
```

New position `FunctionArg`: we're in argument position of a function call
but NOT inside a record literal. This triggers signature help without
record completion.

Token walk tracks:
- The identifier before the first `{` or first argument
- Whether `#` preceded the identifier
- Number of arguments consumed so far (for active parameter)

### Step 3: On-demand type lookup

Shared helper used by both Completion and SignatureHelp:

```purescript
lookupFunctionSig :: Database -> Int -> String -> Aff (Maybe FunctionSig)
lookupFunctionSig db port identifier = do
  -- Try cache first
  cached <- liftEffect $ lookupCachedSig db identifier
  case cached of
    Just sig -> pure (Just sig)
    Nothing -> do
      result <- try $ IDE.queryType port identifier
      case result of
        Left _ -> pure Nothing
        Right response -> do
          -- Parse and cache
          ...
```

### Step 4: Update Completion provider

```purescript
provide: \content line char -> do
  let ctx = analyzeContext content line char
  case ctx.position of
    FieldName -> do
      -- Record field completion (existing + on-demand)
      case ctx.identifier of
        Nothing -> pure []
        Just ident -> do
          sig <- lookupFunctionSig db port ident
          let recordParam = sig >>= getRecordParamAt ctx.argIndex ctx.isPiped
          case recordParam of
            Just fields -> pure (map fieldToCompletion fields)
            Nothing -> pure []
    _ -> pure []
```

### Step 5: Update SignatureHelp provider

```purescript
provide: \content line char -> do
  let ctx = analyzeContext content line char
  case ctx.position of
    FieldValue -> do
      -- Existing: show field type
      ...
    FunctionArg -> do
      -- New: show function signature with active parameter
      case ctx.identifier of
        Nothing -> pure Nothing
        Just ident -> do
          sig <- lookupFunctionSig db port ident
          case sig of
            Nothing -> pure Nothing
            Just s -> pure $ Just
              { signatures: [mkFunctionSignature ident s]
              , activeSignature: 0
              , activeParameter: adjustForPipe ctx.isPiped ctx.argIndex (Array.length s.parameters)
              }
    _ -> pure Nothing
```

### Step 6: Pass port to providers

Add `ProviderContext` to avoid changing signatures repeatedly:

```purescript
type ProviderContext =
  { db :: SQLite.Database
  , port :: Effect Int  -- Effect because port may change
  }
```

### Step 7: Trigger characters

Current: completion on `{` `,`, signature help on `:`.

For function signature help we also want to trigger after a space following
an identifier. But space is too noisy as a trigger character.

Better approach: trigger on `(` as well (for `f (expr)` style), and rely on
**retrigger** — LSP clients retrigger signature help automatically as the
user types if a signature help session is active. So we just need the initial
trigger.

Add `#` as a trigger for signature help:

```purescript
signatureHelpProvider:
  { triggerCharacters: [ ":", "#" ]
  }
```

When `#` is typed, the token *after* `#` will be the function name. But the
user hasn't typed it yet. We need **re-trigger** on the next character.
Alternative: don't trigger on `#`, rely on `{` and `:` triggers plus
manual Ctrl+Space.

For function arg signature help without records, the user can always
Ctrl+Space. This avoids noisy auto-triggering.

## File Changes

| File | Change |
|------|--------|
| `CursorContext.purs` | Return `ContextResult` with identifier, argIndex, isPiped; add `FunctionArg` position |
| `TypeParser.purs` (new) | `parseFunctionSig` — split expandedType into params/return |
| `Completion.purs` | On-demand lookup, use `ContextResult` |
| `SignatureHelp.purs` | Function signature display, active parameter, on-demand lookup |
| `PropIndex.purs` | Add `lookupCachedSig` / `cacheSig` for function signatures |
| `Indexer.purs` | Extract `indexIdentifier` for single-identifier on-demand indexing |
| `Types.purs` | Add `ProviderContext`, update provider type sigs |
| `Plugin.purs` | Thread context to providers |
| `LSP.purs` | Pass port to providers |
| `Test/PluginReact.purs` | Tests for type parsing, `#` context, arg counting |

## Phased Delivery

### Phase 1: On-demand record completion for any function
- Add on-demand psc-ide fallback to existing Completion/SignatureHelp
- Works for `css { | }`, `myConfig { | }`, etc.
- Minimal changes: just add fallback path when SQLite cache misses

### Phase 2: `#` pipe support
- Enrich CursorContext to detect `# functionName {` pattern
- Extract identifier after `#` instead of before `{`

### Phase 3: Full function signature help
- Parse function signatures into parameters
- Track argument index
- Show signature help for non-record arguments
- Active parameter highlighting

### Phase 4: Active parameter with `#`
- Adjust active parameter when `#` is present (last arg consumed)
- Track supplied arguments in token walk

## Risks

**psc-ide latency**: First query ~50ms, cached instant. Acceptable.

**Identifier ambiguity**: Same name in multiple modules. Use import context
to filter. Fall back to first match.

**Open row types**: `Record r` without concrete fields. No completion, which
is correct.

**Argument counting complexity**: PureScript has currying, operators, do-notation.
Perfect arg counting is hard. Start simple (count space-separated tokens at
same depth), improve with user feedback.
