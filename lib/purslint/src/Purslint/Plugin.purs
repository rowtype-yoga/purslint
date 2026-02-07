module Purslint.Plugin where

import Prelude
import Data.Maybe (Maybe)
import Purslint.Rule (Rule)
import Purslint.LSP.Types (CompletionProvider, HoverProvider, CodeActionProvider)

type PluginMetadata = { name :: String, version :: String, description :: String }

type PluginCapabilities =
  { rules :: Array Rule
  , completionProviders :: Array CompletionProvider
  , hoverProviders :: Array HoverProvider
  , codeActionProviders :: Array CodeActionProvider
  }

type Plugin = { metadata :: PluginMetadata, capabilities :: PluginCapabilities }

mkSimplePlugin :: String -> Array Rule -> Plugin
mkSimplePlugin name rules =
  { metadata: { name, version: "1.0.0", description: "" }
  , capabilities: { rules, completionProviders: [], hoverProviders: [], codeActionProviders: [] }
  }
