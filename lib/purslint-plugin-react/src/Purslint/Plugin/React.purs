module Purslint.Plugin.React
  ( plugin
  , pluginWithDb
  ) where

import Prelude
import Data.Maybe (Maybe)
import Effect (Effect)
import Purslint.Plugin (Plugin)
import Purslint.Plugin.React.Rules.TopLevelComponentOnly as TopLevel
import Purslint.Plugin.React.Completion as Completion
import Purslint.Plugin.React.HashCompletion as HashCompletion
import Purslint.Plugin.React.SignatureHelp as SignatureHelp
import Purslint.Plugin.React.PropIndex as PropIndex

plugin :: Plugin
plugin =
  { metadata:
      { name: "yoga-react"
      , version: "1.0.0"
      , description: "React-specific linting rules and IDE features for Yoga.React"
      }
  , capabilities:
      { rules: [ TopLevel.topLevelComponentOnlyRule ]
      , completionProviders: []
      , hoverProviders: []
      , codeActionProviders: []
      , signatureHelpProviders: []
      }
  }

pluginWithDb :: PropIndex.PropsStore -> Effect (Maybe Int) -> Effect Plugin
pluginWithDb db getPort = do
  fnSigHelp <- SignatureHelp.functionSignatureHelpProvider db getPort
  pure
    { metadata:
        { name: "yoga-react"
        , version: "1.0.0"
        , description: "React-specific linting rules and IDE features for Yoga.React"
        }
    , capabilities:
        { rules: [ TopLevel.topLevelComponentOnlyRule ]
        , completionProviders:
            [ Completion.propsCompletionProvider db getPort
            , HashCompletion.hashCompletionProvider getPort
            ]
        , hoverProviders: []
        , codeActionProviders: []
        , signatureHelpProviders:
            [ SignatureHelp.propsSignatureHelpProvider db
            , fnSigHelp
            ]
        }
    }
