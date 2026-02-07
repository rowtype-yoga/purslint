module BadComponent where

import Prelude
import Yoga.React (component)

makeButton :: String -> {}
makeButton label = do
  let btn = component "Button" \_ -> pure {}
  btn {}
