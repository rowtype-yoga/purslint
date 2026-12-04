module Purslint.Fix where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap)
import Data.Maybe (Maybe(..))
import Data.Newtype (un)
import Data.String as String
import Data.String.CodeUnits as StringCU
import Data.Monoid.Disj (Disj(..))
import PureScript.CST (RecoveredParserResult(..), parseExpr, parseModule)
import Purslint.Variables (namesBoundIn, variablesIn)
import PureScript.CST.Traversal (defaultMonoidalVisitor, foldMapExpr)
import PureScript.CST.Types (Expr(..), SourceRange)
import Purslint.Types (LintResult(..), LintWarning(..), ReplacementText(..), Suggestion(..))
import Purslint.ImportFix (addMissingImports)

-- | Extract text at a source range from source code
extractRange :: String -> SourceRange -> String
extractRange source range =
  if startLine == endLine then
    -- Single line extraction
    Array.index lines startLine # foldMap \line -> StringCU.slice startCol endCol line
  else do
    -- Multi-line extraction
    let
      firstLine = startLine # Array.index lines # foldMap (StringCU.drop startCol)
      middleLines = Array.slice (startLine + 1) endLine lines
      lastLine = endLine # Array.index lines # foldMap (StringCU.take endCol)
    ([ firstLine ] <> middleLines <> [ lastLine ]) # String.joinWith "\n"
  where
  lines = source # String.split (String.Pattern "\n")
  startLine = range.start.line
  endLine = range.end.line
  startCol = range.start.column
  endCol = range.end.column

-- | Replace text at a source range with new text
replaceRange :: String -> SourceRange -> String -> String
replaceRange source range replacement = do
  let
    lines = source # String.split (String.Pattern "\n")
    startLine = range.start.line
    endLine = range.end.line
    startCol = range.start.column
    endCol = range.end.column
  if startLine == endLine then
    -- Single line replacement
    case Array.index lines startLine of
      Nothing -> source
      Just line ->
        let
          before = StringCU.take startCol line
          after = StringCU.drop endCol line
          newLine = before <> replacement <> after
          newLines = Array.updateAt startLine newLine lines
        in
          case newLines of
            Nothing -> source
            Just ls -> String.joinWith "\n" ls
  else do
    -- Multi-line replacement
    let
      beforeLines = lines # Array.take startLine
      afterLines = lines # Array.drop (endLine + 1)
      firstLinePart = startLine # Array.index lines # foldMap (StringCU.take startCol)
      lastLinePart = endLine # Array.index lines # foldMap (StringCU.drop endCol)
      newLine = firstLinePart <> replacement <> lastLinePart
    (beforeLines <> [ newLine ] <> afterLines) # String.joinWith "\n"

-- | Apply a single fix to source code
applyFix :: String -> LintWarning -> Maybe String
applyFix source (LintWarning w) = do
  Suggestion s <- w.suggestion
  Just $ addMissingImports s.requiredImports (replaceRange source w.range (un ReplacementText s.replacement))

-- | Apply all fixes to source code (in reverse order to preserve ranges), skipping
-- | overlapping ones, then add the imports the applied fixes need.
applyAllFixes :: String -> LintResult -> String
applyAllFixes source (LintResult result) = addMissingImports applied.requiredImports applied.source
  where
  applied = Array.foldl applyFixIfPossible { source, appliedRanges: [], requiredImports: [] } sortedWarnings

  sortedWarnings = result.warnings # Array.sortBy compareRangesReverse

  compareRangesReverse :: LintWarning -> LintWarning -> Ordering
  compareRangesReverse (LintWarning a) (LintWarning b) =
    case compare b.range.start.line a.range.start.line of
      EQ -> compare b.range.start.column a.range.start.column
      other -> other

  boundHere = case parseModule source of
    ParseSucceeded mod -> namesBoundIn mod
    _ -> []

  -- A name a fix brings in means something else where the module binds it itself.
  introducesBoundName replacement original =
    Array.any (\name -> Array.elem name boundHere && not (Array.elem name (variablesOf original))) (variablesOf replacement)

  variablesOf text = case parseExpr text of
    ParseSucceeded expr -> variablesIn expr
    _ -> []

  applyFixIfPossible acc (LintWarning w) =
    if Array.any (overlaps w.range) acc.appliedRanges then acc
    else case w.suggestion of
      Just (Suggestion s)
        | not (needsHumanInput (un ReplacementText s.replacement))
        , not (introducesBoundName (un ReplacementText s.replacement) (extractRange source w.range)) ->
        { source: replaceRange acc.source w.range (un ReplacementText s.replacement)
        , appliedRanges: Array.cons w.range acc.appliedRanges
        , requiredImports: acc.requiredImports <> s.requiredImports
        }
      _ -> acc

  -- Check if two ranges overlap
  overlaps :: SourceRange -> SourceRange -> Boolean
  overlaps a b =
    not (aEndsBeforeB || bEndsBeforeA)
    where
    aEndsBeforeB = a.end.line < b.start.line || (a.end.line == b.start.line && a.end.column <= b.start.column)
    bEndsBeforeA = b.end.line < a.start.line || (b.end.line == a.start.line && b.end.column <= a.start.column)

-- | A replacement with a typed hole, like `un ?Constructor x`, asks the developer to finish
-- | it with the compiler's help: an editor may offer it, but an automatic fix never applies it.
needsHumanInput :: String -> Boolean
needsHumanInput replacement = case parseExpr replacement of
  ParseSucceeded expr -> hasHole expr
  ParseSucceededWithErrors _ _ -> false
  ParseFailed _ -> false
  where
  hasHole = disj <<< foldMapExpr defaultMonoidalVisitor
    { onExpr = case _ of
        ExprHole _ -> Disj true
        _ -> Disj false
    }
  disj (Disj b) = b
