-- | Just enough of yoga-postgres's query DSL for the corpus to compile; purslint's
-- | Yoga-Postgres rules only look at modules that import `Yoga.Postgres`.
module Yoga.Postgres
  ( Query
  , from
  , select
  , where_
  , orderBy
  , limit
  ) where

data Query = Query

from :: String -> Query
from _ = Query

select :: forall (@fragment :: Symbol). Query -> Query
select query = query

where_ :: forall (@fragment :: Symbol). Query -> Query
where_ query = query

orderBy :: forall (@fragment :: Symbol). Query -> Query
orderBy query = query

limit :: forall (@fragment :: Symbol). Query -> Query
limit query = query
