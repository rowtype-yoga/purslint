module Node.CLI where

import Prelude
import Effect (Effect)

-- | The arguments the user passed to purslint. Under `node -e` or `bun -e` there is no
-- | script path in `process.argv`, so they start one place earlier than usual.
foreign import userArguments :: Effect (Array String)

-- | Get current working directory
foreign import cwd :: Effect String

-- | Ends with this status code once the output is written out. Call it last.
foreign import exit :: Int -> Effect Unit
