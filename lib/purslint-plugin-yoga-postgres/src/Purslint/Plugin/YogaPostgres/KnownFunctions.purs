module Purslint.Plugin.YogaPostgres.KnownFunctions where

import Prelude

import Data.Set (Set)
import Data.Set as Set

knownAggregateFunctions :: Set String
knownAggregateFunctions = Set.fromFoldable
  [ "COUNT"
  , "SUM"
  , "AVG"
  , "MIN"
  , "MAX"
  , "ARRAY_AGG"
  , "STRING_AGG"
  , "BOOL_AND"
  , "BOOL_OR"
  , "EVERY"
  , "JSON_AGG"
  , "JSONB_AGG"
  , "JSON_OBJECT_AGG"
  , "JSONB_OBJECT_AGG"
  ]

knownWindowFunctions :: Set String
knownWindowFunctions = Set.fromFoldable
  [ "ROW_NUMBER"
  , "RANK"
  , "DENSE_RANK"
  , "NTILE"
  , "LAG"
  , "LEAD"
  , "FIRST_VALUE"
  , "LAST_VALUE"
  , "NTH_VALUE"
  , "CUME_DIST"
  , "PERCENT_RANK"
  ]

knownScalarFunctions :: Set String
knownScalarFunctions = Set.fromFoldable
  [ "COALESCE"
  , "NULLIF"
  , "GREATEST"
  , "LEAST"
  , "CAST"
  , "UPPER"
  , "LOWER"
  , "LENGTH"
  , "TRIM"
  , "SUBSTRING"
  , "REPLACE"
  , "CONCAT"
  , "NOW"
  , "DATE_TRUNC"
  , "EXTRACT"
  , "ABS"
  , "CEIL"
  , "FLOOR"
  , "ROUND"
  , "TO_CHAR"
  , "TO_DATE"
  , "TO_TIMESTAMP"
  , "TO_NUMBER"
  , "ARRAY"
  , "UNNEST"
  , "GENERATE_SERIES"
  ]

allKnownFunctions :: Set String
allKnownFunctions = knownAggregateFunctions <> knownWindowFunctions <> knownScalarFunctions

knownSymbolicOperators :: Set String
knownSymbolicOperators = Set.fromFoldable
  -- Comparison
  [ "="
  , "<>"
  , "!="
  , ">"
  , "<"
  , ">="
  , "<="
  -- Arithmetic
  , "+"
  , "-"
  , "*"
  , "/"
  , "%"
  , "^"
  , "|/"
  , "||/"
  , "@"
  -- Bitwise
  , "|"
  , "&"
  , "#"
  , "~"
  , "<<"
  , ">>"
  -- String / concatenation
  , "||"
  -- Pattern matching (regex)
  , "~*"
  , "!~"
  , "!~*"
  , "~~"
  , "~~*"
  , "!~~"
  , "!~~*"
  -- Type cast
  , "::"
  -- JSON / JSONB
  , "->"
  , "->>"
  , "#>"
  , "#>>"
  , "#-"
  , "@>"
  , "<@"
  , "?"
  , "?|"
  , "?&"
  , "@?"
  , "@@"
  -- Array
  , "&&"
  -- Geometric
  , "##"
  , "@-@"
  , "<->"
  , "&<"
  , "&>"
  , "<<|"
  , "|>>"
  , "&<|"
  , "|&>"
  , "~="
  , "?#"
  , "?-"
  , "?-|"
  , "?||"
  , "<^"
  , ">^"
  -- Range / multirange
  , "-|-"
  -- Network address
  , "<<="
  , ">>="
  -- Full-text search
  , "!!"
  -- PostGIS
  , "&&&"
  , "<#>"
  , "<<->>"
  , "|=|"
  -- pg_trgm
  , "<%"
  , "%>"
  , "<<%"
  , "%>>"
  -- hstore
  , "#="
  , "%%"
  -- ltree
  , "^<@"
  , "^@>"
  , "^~"
  , "^@"
  -- cube
  , "<=>"
  , "~>"
  ]

knownKeywords :: Set String
knownKeywords = Set.fromFoldable
  [ "AND"
  , "OR"
  , "NOT"
  , "IS"
  , "NULL"
  , "AS"
  , "ASC"
  , "DESC"
  , "OVER"
  , "PARTITION"
  , "BY"
  , "ORDER"
  , "NULLS"
  , "FIRST"
  , "LAST"
  , "IN"
  , "ANY"
  , "ALL"
  , "SOME"
  , "EXISTS"
  , "BETWEEN"
  , "SYMMETRIC"
  , "CASE"
  , "WHEN"
  , "THEN"
  , "ELSE"
  , "END"
  , "TRUE"
  , "FALSE"
  , "LIKE"
  , "ILIKE"
  , "SIMILAR"
  , "TO"
  , "DISTINCT"
  , "ON"
  , "FROM"
  , "WHERE"
  , "HAVING"
  , "GROUP"
  , "LIMIT"
  , "OFFSET"
  , "DO"
  , "UPDATE"
  , "SET"
  ]
