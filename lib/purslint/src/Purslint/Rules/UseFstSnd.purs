module Purslint.Rules.UseFstSnd where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Binder(..), Expr(..), Ident(..), Name(..), Proper(..), QualifiedName(..), Wrapped(..))

-- | Rule: \(Tuple x y) -> x -> fst
-- | Also: \(Tuple x y) -> y -> snd
useFstSndRule :: Rule
useFstSndRule = mkVisitorRule (RuleId "UseFstSnd") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case expr of
    -- Match: \(Tuple x y) -> x or \(Tuple x y) -> y
    ExprLambda { binders, body } ->
      case NEA.toArray binders of
        [binder] ->
          case getTupleBinderNames binder of
            Just { first, second } ->
              case body of
                ExprIdent (QualifiedName { module: Nothing, name: Ident bodyName }) 
                  | bodyName == first ->
                    [ LintWarning
                        { ruleId: RuleId "UseFstSnd"
                        , message: WarningMessage "\\(Tuple x y) -> x can be simplified to fst"
                        , range: rangeOf expr
                        , severity: Warning
                        , suggestion: Just $ Suggestion
                            { replacement: ReplacementText "fst"
                            , description: SuggestionDescription "Use fst instead of lambda extracting first element"
                              , requiredImports: [ importing "Data.Tuple" "fst" ]
                            }
                        }
                    ]
                  | bodyName == second ->
                    [ LintWarning
                        { ruleId: RuleId "UseFstSnd"
                        , message: WarningMessage "\\(Tuple x y) -> y can be simplified to snd"
                        , range: rangeOf expr
                        , severity: Warning
                        , suggestion: Just $ Suggestion
                            { replacement: ReplacementText "snd"
                            , description: SuggestionDescription "Use snd instead of lambda extracting second element"
                              , requiredImports: [ importing "Data.Tuple" "snd" ]
                            }
                        }
                    ]
                _ -> []
            Nothing -> []
        _ -> []
    _ -> []

  getTupleBinderNames :: Binder Void -> Maybe { first :: String, second :: String }
  getTupleBinderNames (BinderParens (Wrapped { value: inner })) = getTupleBinderNames inner
  getTupleBinderNames (BinderConstructor (QualifiedName { name: Proper ctorName }) binders) 
    | ctorName == "Tuple" =
      case binders of
        [firstBinder, secondBinder] ->
          case nameOrWildcard firstBinder, nameOrWildcard secondBinder of
            Just first, Just second -> Just { first, second }
            _, _ -> Nothing
        _ -> Nothing
  getTupleBinderNames _ = Nothing

  -- | A wildcard stands for the part the lambda drops; "_" never equals a name in the body.
  nameOrWildcard :: Binder Void -> Maybe String
  nameOrWildcard = case _ of
    BinderWildcard _ -> Just "_"
    binder -> getBinderName binder

  getBinderName :: Binder Void -> Maybe String
  getBinderName (BinderVar (Name { name: Ident name })) = Just name
  getBinderName (BinderWildcard _) = Nothing -- wildcards can't be referenced in body
  getBinderName (BinderParens (Wrapped { value: inner })) = getBinderName inner
  getBinderName _ = Nothing

