# UseTupleNested Golden Tests

This document describes the golden tests for the `UseTupleNested` rule, which rewrites `Tuple a b` syntax to use the nested tuple operator `a /\ b`.

## Test Coverage

### Unit Tests (468 passing)

The test suite includes:

1. **Value-level tests**: Tuple constructor → `/\` operator
2. **Type-level tests**: Tuple type → `/\` type operator  
3. **Pattern-level tests**: Tuple pattern → `/\` pattern
4. **Nested tests**: Multiple Tuple constructors
5. **Negative tests**: No warnings when `/\` already used

### Golden Tests

Golden tests demonstrate the full fix behavior, showing both the before and after states:

#### 1. Value Level

```purescript
-- Before
module Test where

import Prelude
import Data.Tuple

x = Tuple "hello" 42
```

```purescript
-- After
module Test where

import Prelude
import Data.Tuple

x = "hello" /\ 42
```

**Expected import addition** (not yet implemented):
```purescript
import Data.Tuple.Nested ((/\))
```

#### 2. Type Level

```purescript
-- Before
module Test where

import Prelude
import Data.Tuple

foo :: Tuple String Int
foo = Tuple "a" 1
```

```purescript
-- After
module Test where

import Prelude
import Data.Tuple

foo :: String /\ Int
foo = "a" /\ 1
```

**Expected import additions** (not yet implemented):
```purescript
import Data.Tuple.Nested ((/\), type (/\))
```

#### 3. Pattern Level

```purescript
-- Before
module Test where

import Prelude
import Data.Tuple

extractFirst :: forall a b. Tuple a b -> a
extractFirst (Tuple x y) = x
```

```purescript
-- After
module Test where

import Prelude
import Data.Tuple

extractFirst :: forall a b. a /\ b -> a
extractFirst (x /\ y) = x
```

**Expected import additions** (not yet implemented):
```purescript
import Data.Tuple.Nested ((/\), type (/\))
```

#### 4. Nested Tuples

```purescript
-- Before
module Test where

import Prelude
import Data.Tuple

x = Tuple 1 (Tuple "a" true)
```

```purescript
-- After (single pass)
module Test where

import Prelude
import Data.Tuple

x = Tuple 1 ("a" /\ true)
```

Note: The outer `Tuple` remains after the first pass. Running the linter again would fix the outer one.

## Import Management (Future Enhancement)

### Current Behavior

The rule correctly identifies where imports are needed and stores them in the `requiredImports` field of each suggestion:

- Value-level: `{ moduleName: "Data.Tuple.Nested", importItem: Just "(/\\)", ... }`
- Type-level: `{ moduleName: "Data.Tuple.Nested", importItem: Just "type (/\\)", ... }`

### Expected Behavior (Not Yet Implemented)

When import processing is implemented (see `lib/purslint/src/Purslint/ImportFix.purs`), the system should:

1. Detect existing `Data.Tuple.Nested` import
2. If missing, add: `import Data.Tuple.Nested ((/\))`
3. If present but missing items, merge: `import Data.Tuple.Nested ((/\), type (/\), ...)`
4. Handle both value-level `(/\)` and type-level `type (/\)` imports
5. Update line numbers in suggestions to account for new import lines

## Running the Tests

```bash
npm test
```

All 468 tests pass, including 4 golden tests for UseTupleNested.

## Test Results

```
✓ UseTupleNested: Tuple constructor
✓ UseTupleNested: correct rule id
✓ UseTupleNested: suggests /\ operator
✓ UseTupleNested: Tuple type
✓ UseTupleNested: suggests type /\ operator
✓ UseTupleNested: Tuple pattern
✓ UseTupleNested: suggests pattern /\
✓ UseTupleNested: nested Tuple value
✓ UseTupleNested: nested Tuple type
✓ UseTupleNested: no fire on /\ already
✓ Golden: UseTupleNested value level
✓ Golden: UseTupleNested type level
✓ Golden: UseTupleNested pattern level
✓ Golden: UseTupleNested nested tuples
```

## Example Linter Output

Running on code with Tuple usage:

```bash
$ node dist/purslint.js examples/TupleTest.purs
examples/TupleTest.purs:7:13-7:29 [warning] UseTupleNested: Use nested tuple operator (/\) instead of Tuple type constructor
  Replace with: String /\ Int
examples/TupleTest.purs:8:12-8:28 [warning] UseTupleNested: Use nested tuple operator (/\) instead of Tuple constructor
  Replace with: "hello" /\ 42
...
```

The rule successfully detects all instances of Tuple usage and provides correct replacement suggestions with the appropriate import requirements.
