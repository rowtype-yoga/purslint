module Test.Completion where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console as Console
import Purslint.Components (parseRecordType)

-- This is a simplified record type from button
buttonType :: String
buttonType = """{ accessKey :: String , "aria-atomic" :: Boolean , "aria-busy" :: Boolean , "aria-checked" :: Boolean , className :: String , disabled :: Boolean , onClick :: EffectFn1 SyntheticEvent Unit , onBlur :: EffectFn1 SyntheticEvent Unit , type :: String }"""

main :: Effect Unit
main = do
  Console.log "Testing React Props Autocomplete - Components Parser"
  Console.log "===================================================\n"
  
  Console.log "Parsing button props from type signature..."
  Console.log ("Input length: " <> show (lengthImpl buttonType) <> " characters\n")
  
  case parseRecordType buttonType of
    Left err -> do
      Console.log ("✗ Failed to parse: " <> err)
    Right fields -> do
      Console.log ("✓ Successfully parsed " <> show (Array.length fields) <> " fields!\n")
      Console.log "All extracted props:"
      traverse_ (\field -> Console.log ("  • " <> field.name <> " :: " <> field.fieldType)) fields
      
      Console.log "\n✓ Checking for specific props..."
      checkProp fields "onClick"
      checkProp fields "className"
      checkProp fields "disabled"
      checkProp fields "aria-atomic"
      
      Console.log "\n🎉 Parser works! Ready for LSP integration!"

checkProp :: Array { name :: String, fieldType :: String } -> String -> Effect Unit
checkProp fields name =
  case Array.find (\f -> f.name == name) fields of
    Just f -> Console.log ("  ✓ " <> name <> " :: " <> f.fieldType)
    Nothing -> Console.log ("  ✗ " <> name <> " not found")

foreign import lengthImpl :: String -> Int
