module TupleTest where

import Prelude
import Data.Tuple (Tuple(..))

-- Value level examples
example1 :: Tuple String Int
example1 = Tuple "hello" 42

example2 = Tuple 1 (Tuple "nested" true)

-- Pattern matching examples
extractFirst :: forall a b. Tuple a b -> a
extractFirst (Tuple x _) = x

-- Type level examples
myFunction :: Tuple Int String -> Tuple Boolean (Tuple Char Number)
myFunction x = Tuple true (Tuple 'a' 3.14)
