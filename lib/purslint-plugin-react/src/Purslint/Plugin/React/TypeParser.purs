module Purslint.Plugin.React.TypeParser
  ( FunctionSig
  , parseFunctionSig
  , lastParamType
  , matchesLastParam
  , normalizeType
  ) where

import Prelude
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), indexOf, trim)
import Data.String.CodeUnits as CU

type FunctionSig =
  { parameters :: Array String
  , returnType :: String
  }

parseFunctionSig :: String -> FunctionSig
parseFunctionSig raw = do
  let afterForall = stripForall (trim raw)
  let afterConstraints = stripConstraints afterForall
  let segments = splitArrow afterConstraints
  case Array.unsnoc segments of
    Nothing -> { parameters: [], returnType: trim raw }
    Just { init, last } -> { parameters: map trim init, returnType: trim last }

lastParamType :: String -> Maybe String
lastParamType raw = do
  let sig = parseFunctionSig raw
  Array.last sig.parameters

matchesLastParam :: String -> String -> Boolean
matchesLastParam targetType expandedType =
  case lastParamType expandedType of
    Nothing -> false
    Just lp -> normalizeType lp == normalizeType targetType

normalizeType :: String -> String
normalizeType = trim

-- | Strip ∀ (vars ∷ Kind). prefix
-- Finds the `. ` that ends the forall binder, respecting nested parens
stripForall :: String -> String
stripForall str =
  case indexOf (Pattern "\x2200") str of
    Nothing -> str
    Just _ -> findForallDot str 0 0
  where
  findForallDot s idx depth
    | idx >= CU.length s = s
    | otherwise =
        case CU.charAt idx s of
          Just '(' -> findForallDot s (idx + 1) (depth + 1)
          Just ')' -> findForallDot s (idx + 1) (max 0 (depth - 1))
          Just '.' | depth == 0 -> trim (CU.drop (idx + 1) s)
          _ -> findForallDot s (idx + 1) depth

-- | Strip Constraint ⇒ prefixes repeatedly
stripConstraints :: String -> String
stripConstraints str = findTopLevelFatArrow str 0 0
  where
  findTopLevelFatArrow s idx depth
    | idx >= CU.length s = s
    | otherwise =
        case CU.charAt idx s of
          Just '(' -> findTopLevelFatArrow s (idx + 1) (depth + 1)
          Just ')' -> findTopLevelFatArrow s (idx + 1) (max 0 (depth - 1))
          Just '{' -> findTopLevelFatArrow s (idx + 1) (depth + 1)
          Just '}' -> findTopLevelFatArrow s (idx + 1) (max 0 (depth - 1))
          Just '\x21D2' | depth == 0 -> stripConstraints (trim (CU.drop (idx + 1) s))
          _ -> findTopLevelFatArrow s (idx + 1) depth

-- | Split on top-level → (U+2192), respecting parens/braces
splitArrow :: String -> Array String
splitArrow str = go str 0 0 []
  where
  go s idx depth acc
    | idx >= CU.length s =
        let
          remaining = trim s
        in
          if remaining == "" then acc else Array.snoc acc remaining
    | otherwise =
        case CU.charAt idx s of
          Just '(' -> go s (idx + 1) (depth + 1) acc
          Just ')' -> go s (idx + 1) (max 0 (depth - 1)) acc
          Just '{' -> go s (idx + 1) (depth + 1) acc
          Just '}' -> go s (idx + 1) (max 0 (depth - 1)) acc
          Just '\x2192' | depth == 0 -> do
            let segment = trim (CU.take idx s)
            let rest = CU.drop (idx + 1) s
            go rest 0 0 (Array.snoc acc segment)
          _ -> go s (idx + 1) depth acc
