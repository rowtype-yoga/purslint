module VariousCases where

import Prelude
import Yoga.React (component)

-- Good: top-level
button1 :: {} -> {}
button1 = component "Button1" \_ -> pure {}

-- Good: top-level in where clause
button2 :: {} -> {}
button2 = foo
  where
  foo = component "Button2" \_ -> pure {}

-- Bad: nested in do block
bad1 :: String -> {}
bad1 label = do
  let btn = component "BadButton1" \_ -> pure {}
  pure (btn {})

-- Bad: nested in lambda
bad2 :: (String -> {}) -> {}
bad2 f = (\x -> component "BadButton2" \_ -> pure {}) "foo"

-- Bad: nested in case
bad3 :: Boolean -> {}
bad3 flag = case flag of
  true -> component "BadButton3" \_ -> pure {}
  false -> {}

-- Bad: nested in let expression
bad4 :: {}
bad4 = 
  let nested = component "BadButton4" \_ -> pure {}
  in nested {}
