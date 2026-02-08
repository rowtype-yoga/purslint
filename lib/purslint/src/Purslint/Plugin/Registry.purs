module Purslint.Plugin.Registry where

import Prelude
import Data.Array (concat, filter)
import Data.Foldable (elem)
import Purslint.Plugin (Plugin)
import Purslint.Rule (Rule)
import Purslint.LSP.Types (CompletionProvider, HoverProvider, CodeActionProvider, SignatureHelpProvider)

type PluginRegistry = { plugins :: Array Plugin }

mkRegistry :: Array Plugin -> PluginRegistry
mkRegistry plugins = { plugins }

getAllRules :: PluginRegistry -> Array Rule
getAllRules registry = concat $ map (\p -> p.capabilities.rules) registry.plugins

getEnabledRules :: Array String -> PluginRegistry -> Array Rule
getEnabledRules enabledPlugins registry = do
  let enabledPluginObjects = filter (\p -> elem p.metadata.name enabledPlugins) registry.plugins
  concat $ map (\p -> p.capabilities.rules) enabledPluginObjects

getCompletionProviders :: Array String -> PluginRegistry -> Array CompletionProvider
getCompletionProviders enabledPlugins registry = do
  let enabledPluginObjects = filter (\p -> elem p.metadata.name enabledPlugins) registry.plugins
  concat $ map (\p -> p.capabilities.completionProviders) enabledPluginObjects

getHoverProviders :: Array String -> PluginRegistry -> Array HoverProvider
getHoverProviders enabledPlugins registry = do
  let enabledPluginObjects = filter (\p -> elem p.metadata.name enabledPlugins) registry.plugins
  concat $ map (\p -> p.capabilities.hoverProviders) enabledPluginObjects

getCodeActionProviders :: Array String -> PluginRegistry -> Array CodeActionProvider
getCodeActionProviders enabledPlugins registry = do
  let enabledPluginObjects = filter (\p -> elem p.metadata.name enabledPlugins) registry.plugins
  concat $ map (\p -> p.capabilities.codeActionProviders) enabledPluginObjects

getSignatureHelpProviders :: Array String -> PluginRegistry -> Array SignatureHelpProvider
getSignatureHelpProviders enabledPlugins registry = do
  let enabledPluginObjects = filter (\p -> elem p.metadata.name enabledPlugins) registry.plugins
  concat $ map (\p -> p.capabilities.signatureHelpProviders) enabledPluginObjects
