-- | Code that triggers the plugin rules, so the fix-safety harness exercises them.
module Test.FixSafety.Corpus.Plugins where

import Prelude

import Yoga.Postgres (Query, from, limit, orderBy, select, where_)

-- | React: a component created inside another definition's body.
component :: forall a. String -> (Unit -> a) -> a
component _ render = render unit

nestedComponent :: Int
nestedComponent = do
  let inner = component "Inner" \_ -> 1
  inner

unbalancedParens :: Query
unbalancedParens = from "users" # where_ @"(id = 1"

unknownOperator :: Query
unknownOperator = from "users" # where_ @"id === 1"

incompletePredicate :: Query
incompletePredicate = from "users" # where_ @"id = 1 AND"

unknownFunction :: Query
unknownFunction = from "users" # select @"frobnicate(name)"

badOrdering :: Query
badOrdering = from "users" # orderBy @"name,"

badLimit :: Query
badLimit = from "users" # limit @"many"
