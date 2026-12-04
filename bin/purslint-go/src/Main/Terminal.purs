-- | The terminal's width, asked of `stty`, which reads it off the terminal itself.
module Main.Terminal (columns) where

import Effect (Effect)

-- | The terminal's width in columns, or 0 where `stty` can't tell, as on Windows or
-- | without a terminal.
columns :: Effect Int
columns = columnsImpl

foreign import columnsImpl :: Effect Int
