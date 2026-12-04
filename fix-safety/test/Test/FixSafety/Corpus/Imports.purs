-- | Code that triggers the rules which check where a name comes from, written with the
-- | imports real code uses, so the fix-safety harness checks their fixes too. It must
-- | compile: the harness package builds it.
module Test.FixSafety.Corpus.Imports where

import Prelude

import Control.Alt ((<|>))
import Control.Plus (empty)
import Data.Array (head, length, sort, zipWith, (!!))
import Data.Foldable (all)
import Data.List.Lazy as Lazy
import Data.List.Lazy (repeat, take)
import Data.Maybe (Maybe, maybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)

alternativeLaw :: Maybe Int -> Maybe Int
alternativeLaw x = empty <|> x

useAnd :: Array Boolean -> Boolean
useAnd xs = all identity xs

useFor :: Array Int -> (Int -> Effect Unit) -> Effect (Array Unit)
useFor xs act = flip traverse xs act

useFromMaybe :: Maybe Int -> Int
useFromMaybe m = maybe 0 identity m

useHead :: Array Int -> Maybe Int
useHead xs = xs !! 0

useIsJust :: Maybe Int -> Boolean
useIsJust m = maybe false (const true) m

useIsNothing :: Maybe Int -> Boolean
useIsNothing m = maybe true (const false) m

useMinimumSort :: Array Int -> Maybe Int
useMinimumSort xs = head (sort xs)

useNull :: Array Int -> Boolean
useNull xs = length xs == 0

useReplicate :: Int -> Lazy.List Int
useReplicate n = take n (repeat 1)

useZip :: Array Int -> Array String -> Array (Tuple Int String)
useZip xs ys = zipWith Tuple xs ys
