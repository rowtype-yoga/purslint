# UseTupleNested Rule

## Overview

A new linting rule that rewrites `Tuple a b` syntax to use the nested tuple operator `a /\ b` at the type, value, and pattern levels.

## What it does

The rule detects usage of the `Tuple` constructor and suggests rewriting to the `/\` operator:

### Type Level
```purescript
-- Before
foo :: Tuple String Int
nested :: Tuple String (Tuple Int Boolean)

-- After
foo :: String /\ Int
nested :: String /\ Int /\ Boolean
```

### Value Level
```purescript
-- Before
myTuple = Tuple "hello" 42
nested = Tuple "a" (Tuple 1 true)

-- After
myTuple = "hello" /\ 42
nested = "a" /\ 1 /\ true
```

### Pattern Matching
```purescript
-- Before
extractFirst (Tuple x y) = x

-- After
extractFirst (x /\ y) = x
```

## Import Management

The rule automatically suggests the required imports:
- `(/\)` for value-level constructor
- `type (/\)` for type-level operator

Both from `Data.Tuple.Nested`

## Files Modified

1. **New Rule**: `lib/purslint/src/Purslint/Rules/UseTupleNested.purs`
2. **CLI Registration**: `bin/purslint-cli/src/Main.purs` (now 82 rules)
3. **LSP Registration**: `bin/purslint-lsp/src/LSP.purs`
4. **Test Registration**: `test/Test/Main.purs`

## Test Results

Running on `examples/TupleTest.purs`:
```
✓ Detects type-level Tuple usage
✓ Detects value-level Tuple constructor
✓ Detects pattern-level Tuple in binders
✓ Provides correct replacement suggestions
✓ Suggests appropriate imports
```

All warnings trigger correctly with proper suggestions and import recommendations.
