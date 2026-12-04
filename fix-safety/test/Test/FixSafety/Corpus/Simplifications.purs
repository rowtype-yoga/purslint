-- | Code that triggers the rules no other corpus file does, so the fix-safety harness
-- | checks their fixes too. It must compile: the harness package builds it.
module Test.FixSafety.Corpus.Simplifications where

import Prelude

import Control.Alt ((<|>))
import Control.Alternative (guard)
import Control.Plus (empty)
import Data.Array (catMaybes, filter, find, findIndex, head, mapMaybe, reverse)
import Data.Either (Either(..), either)
import Data.Foldable (foldl, foldr)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst, snd)

alternativeLaw :: Maybe Int -> Maybe Int
alternativeLaw x = empty <|> x

evaluateBool :: Boolean -> Boolean
evaluateBool foo = true && foo

evaluateConst :: Int -> Int
evaluateConst foo = const 42 foo

evaluateEither :: String
evaluateEither = either show identity (Left 42)

evaluateFst :: Int
evaluateFst = fst (Tuple 1 2)

nothingBind :: Maybe String
nothingBind = Nothing >>= justShow

justShow :: Int -> Maybe String
justShow n = Just (show n)

redundantGuard :: Maybe Unit
redundantGuard = guard true

redundantId :: Int
redundantId = identity 42

redundantNegate :: Int
redundantNegate = negate (negate 5)

redundantReverse :: Array Int
redundantReverse = reverse (reverse [ 1, 2, 3 ])

unlessNot :: forall m. Applicative m => Boolean -> m Unit -> m Unit
unlessNot cond action = unless (not cond) action

useApplicative :: Maybe Int -> Maybe Int
useApplicative y = pure increment <*> y

increment :: Int -> Int
increment n = n + 1

useComparing :: forall a. (a -> Int) -> a -> a -> Ordering
useComparing f = \a b -> compare (f a) (f b)

useEitherMap :: forall e a b. (a -> b) -> Either e a -> Either e b
useEitherMap f = either Left (Right <<< f)

useElemIndex :: Int -> Array Int -> Maybe Int
useElemIndex a xs = findIndex (\y -> y == a) xs

useFindMap :: Maybe Int
useFindMap = head (mapMaybe positive [ -1, 2, 3 ])

positive :: Int -> Maybe Int
positive n = if n > 0 then Just n else Nothing

useFoldBool :: Array Boolean -> Boolean
useFoldBool xs = foldr (&&) true xs

useFromJust :: Int
useFromJust = fromMaybe 0 (Just 1)

useFstSnd :: Tuple Int Int -> Int
useFstSnd = \(Tuple a _) -> a

useGuardMaybe :: Boolean -> Int -> Maybe Int
useGuardMaybe c x = if c then Just x else Nothing

useLastReverse :: Maybe Int
useLastReverse = head (reverse [ 1, 2, 3 ])

useMapMaybe :: Array Int
useMapMaybe = catMaybes (map positive [ 1, 2, 3 ])

useMaybeMap :: forall a b. (a -> b) -> Maybe a -> Maybe b
useMaybeMap f = maybe Nothing (Just <<< f)

flattenCase :: Maybe Int -> Maybe Int -> Int
flattenCase x y = case x of
  Just a -> case y of
    Just b -> a + b
    _ -> 0
  _ -> 0

useUncurry :: Tuple Int Int -> Int
useUncurry p = add (fst p) (snd p)

useLetForPure :: Maybe Int
useLetForPure = do
  x <- pure 1
  Just (x + 1)

discardedTraverse :: Maybe Unit
discardedTraverse = void (traverse justShow [ 1, 2 ])

useSum :: Array Int -> Int
useSum xs = foldl (+) 0 xs

useAnyFind :: Array Int -> Boolean
useAnyFind xs = isJust (find (_ > 2) xs)

useFold :: Array String -> String
useFold xs = foldr (<>) mempty xs

booleanIf :: Boolean -> Boolean -> Boolean
booleanIf ready checked = if ready then checked else false

arithmeticIdentity :: Int -> Int
arithmeticIdentity count = count + 0

filterFusion :: Array Int -> Array Int
filterFusion xs = filter (_ > 1) (filter (_ < 10) xs)
