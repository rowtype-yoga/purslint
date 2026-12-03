module Purslint.Rules.UseCaseOf where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldMap, sum)
import Data.Maybe (Maybe(..), maybe)
import Data.Monoid (power)
import Data.String as String
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import Purslint.Layout (commentCount, isComment, printNodeAt)
import Purslint.Print (printBinder)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkModuleAndVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (class RangeOf, class TokensOf, rangeOf, tokensOf)
import PureScript.CST.Range.TokenList as TokenList
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Declaration(..), Guarded(..), GuardedExpr(..), Ident(..), LetBinding(..), Module(..), ModuleBody(..), Name(..), ValueBindingFields, Where(..))

-- | Rule: Functions with multiple clauses where the name repeats can use case _ of
-- |
-- | foo x = expr1
-- | foo y = expr2
-- |
-- | becomes:
-- |
-- | foo = case _ of
-- |   x -> expr1
-- |   y -> expr2
useCaseOfRule :: Rule
useCaseOfRule = mkModuleAndVisitorRule (RuleId "UseCaseOf") topLevelClauses visitor
  where
  topLevelClauses :: RuleContext -> Module Void -> Array LintWarning
  topLevelClauses _ctx (Module { body: ModuleBody body }) = groupByName body.decls # Array.concatMap (checkGroup 0)

  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onDecl = checkDecl }

  -- Check where bindings in declarations
  checkDecl :: Declaration Void -> Array LintWarning
  checkDecl = case _ of
    DeclValue { guarded } -> checkGuarded guarded
    _ -> []

  checkGuarded :: Guarded Void -> Array LintWarning
  checkGuarded = case _ of
    Unconditional _ (Where { bindings: Just (Tuple _ letBindings) }) ->
      checkLetBindings letBindings
    Guarded guards -> foldMap checkGuardedExpr (NEA.toArray guards)
    _ -> []

  checkGuardedExpr :: GuardedExpr Void -> Array LintWarning
  checkGuardedExpr (GuardedExpr { where: Where { bindings: Just (Tuple _ letBindings) } }) =
    checkLetBindings letBindings
  checkGuardedExpr _ = []

  checkLetBindings :: NEA.NonEmptyArray (LetBinding Void) -> Array LintWarning
  checkLetBindings bindings =
    let
      vbs = NEA.toArray bindings # Array.mapMaybe case _ of
        LetBindingName vb -> Just vb
        _ -> Nothing
      -- Get the base indentation from first binding
      baseCol = case Array.head vbs of
        Just vb -> (rangeOf (LetBindingName vb)).start.column
        Nothing -> 0
      groups = groupByNameVB vbs
    in
      groups # Array.concatMap (checkGroup baseCol)

  -- Group consecutive DeclValue with same name (for top-level)
  groupByName :: Array (Declaration Void) -> Array (Array (ValueBindingFields Void))
  groupByName decls = go [] Nothing decls
    where
    go :: Array (Array (ValueBindingFields Void)) -> Maybe { name :: String, clauses :: Array (ValueBindingFields Void) } -> Array (Declaration Void) -> Array (Array (ValueBindingFields Void))
    go acc current arr = case Array.uncons arr of
      Nothing -> case current of
        Nothing -> acc
        Just c -> Array.snoc acc c.clauses
      Just { head: d, tail: rest } -> case d of
        DeclValue vb ->
          let
            name = getName vb
          in
            case current of
              Nothing -> go acc (Just { name, clauses: [ vb ] }) rest
              Just c | c.name == name -> go acc (Just { name, clauses: Array.snoc c.clauses vb }) rest
              Just c -> go (Array.snoc acc c.clauses) (Just { name, clauses: [ vb ] }) rest
        _ -> case current of
          Nothing -> go acc Nothing rest
          Just c -> go (Array.snoc acc c.clauses) Nothing rest

  -- Group consecutive ValueBindingFields with same name (for where bindings)
  groupByNameVB :: Array (ValueBindingFields Void) -> Array (Array (ValueBindingFields Void))
  groupByNameVB vbs = go [] Nothing vbs
    where
    go :: Array (Array (ValueBindingFields Void)) -> Maybe { name :: String, clauses :: Array (ValueBindingFields Void) } -> Array (ValueBindingFields Void) -> Array (Array (ValueBindingFields Void))
    go acc current arr = case Array.uncons arr of
      Nothing -> case current of
        Nothing -> acc
        Just c -> Array.snoc acc c.clauses
      Just { head: vb, tail: rest } ->
        let
          name = getName vb
        in
          case current of
            Nothing -> go acc (Just { name, clauses: [ vb ] }) rest
            Just c | c.name == name -> go acc (Just { name, clauses: Array.snoc c.clauses vb }) rest
            Just c -> go (Array.snoc acc c.clauses) (Just { name, clauses: [ vb ] }) rest

  getName :: ValueBindingFields Void -> String
  getName vb = case vb.name of
    Name { name: Ident n } -> n

  checkGroup :: Int -> Array (ValueBindingFields Void) -> Array LintWarning
  checkGroup baseCol clauses
    | Array.length clauses < 2 = []
    | not (Array.all hasBindersAndUnconditional clauses) = []
    | otherwise = foldMap
        ( \first ->
            let
              name = getName first
              numArgs = Array.length first.binders
              -- Check all clauses have same number of binders
              sameBinders = Array.all (\vb -> Array.length vb.binders == numArgs) clauses
            in
              if not sameBinders || numArgs == 0 then []
              else
                let
                  -- Build the replacement
                  indent = power " " baseCol
                  wildcards = Array.replicate numArgs "_" # String.joinWith ", "
                  caseHeader = name <> " = case " <> wildcards <> " of"
                  caseArms = clauses # Array.mapMaybe (formatClause (baseCol + 2))
                  replacement = caseHeader <> "\n" <> (caseArms # map ((indent <> "  ") <> _) # String.joinWith "\n")
                  -- Comments between or inside the clauses' heads would be lost
                  keepsEveryComment = Array.length caseArms == Array.length clauses
                    && sum (map clauseComments clauses) == sum (map keptComments clauses)
                    && sum (map (commentsBefore <<< LetBindingName) (Array.drop 1 clauses)) == 0
                  -- Range spans from first clause to last
                  firstRange = rangeOf (LetBindingName first)
                  lastRange = case Array.last clauses of
                    Just lst -> rangeOf (LetBindingName lst)
                    Nothing -> firstRange
                  fullRange = { start: firstRange.start, end: lastRange.end }
                in
                  [ LintWarning
                      { ruleId: RuleId "UseCaseOf"
                      , message: WarningMessage $ "Function '" <> name <> "' has " <> show (Array.length clauses) <> " clauses - consider using case _ of"
                      , range: fullRange
                      , severity: Refactor
                      , suggestion:
                          if keepsEveryComment then Just $ Suggestion
                            { replacement: ReplacementText replacement
                            , description: SuggestionDescription "Convert to case _ of"
                            , requiredImports: []
                            }
                          else Nothing
                      }
                  ]
        )
        (Array.head clauses)

  hasBindersAndUnconditional :: ValueBindingFields Void -> Boolean
  hasBindersAndUnconditional vb = case vb.guarded of
    Unconditional _ (Where { bindings: Nothing }) -> Array.length vb.binders > 0
    Unconditional _ (Where { bindings: Just _ }) -> Array.length vb.binders > 0
    _ -> false

  -- | A clause as a case arm at the given column: its binders, then its body, then its
  -- | `where` bindings, each printed so that layout still holds.
  formatClause :: Int -> ValueBindingFields Void -> Maybe String
  formatClause armCol vb = case vb.guarded of
    Unconditional _ (Where { expr, bindings })
      | Array.all singleLine vb.binders ->
          Just $ String.joinWith ", " (map printBinder vb.binders) <> " ->" <> body expr <> whereBindings bindings
    _ -> Nothing
    where
    body expr
      | singleLine expr = " " <> printNodeAt 0 expr
      | otherwise = "\n" <> power " " (armCol + 2) <> printNodeAt (armCol + 2) expr
    whereBindings = case _ of
      Nothing -> ""
      Just (_ /\ letBindings) ->
        "\n" <> power " " (armCol + 2) <> "where"
          <> foldMap (\binding -> "\n" <> power " " (armCol + 4) <> printNodeAt (armCol + 4) binding) (NEA.toArray letBindings)

  singleLine :: forall node. RangeOf node => node -> Boolean
  singleLine node = (rangeOf node).start.line == (rangeOf node).end.line

  -- | Comments a clause carries, other than those before its name.
  clauseComments :: ValueBindingFields Void -> Int
  clauseComments vb = commentCount (LetBindingName vb)

  -- | Comments the case arm keeps: those in the body and the `where` bindings.
  keptComments :: ValueBindingFields Void -> Int
  keptComments vb = case vb.guarded of
    Unconditional _ (Where { expr, bindings }) ->
      withLeading expr + maybe 0 (\(_ /\ letBindings) -> sum (map withLeading (NEA.toArray letBindings))) bindings
    _ -> 0
    where
    withLeading :: forall node. TokensOf node => node -> Int
    withLeading node = commentCount node + commentsBefore node

  commentsBefore :: forall node. TokensOf node => node -> Int
  commentsBefore node = case Array.head (TokenList.toArray (tokensOf node)) of
    Just first -> Array.length (Array.filter isComment first.leadingComments)
    Nothing -> 0
