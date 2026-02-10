module Test.LSP.TCP (queryTcp) where

import Prelude
import Effect.Aff (Aff)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)

foreign import queryTcpImpl :: Int -> String -> EffectFnAff String

queryTcp :: Int -> String -> Aff String
queryTcp port message = fromEffectFnAff $ queryTcpImpl port message
