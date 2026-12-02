module Hazy.IO where

import Data.Text (Text)
import System.IO (Handle)

hint :: !(Handle -> Text)
stdin :: !Handle
stdout :: !Handle
stderr :: !Handle
openFile :: !(Text -> Int -> IO Handle)
hClose :: !(Handle -> IO ())
hGetLineUTF8 :: !(Handle -> IO Text)
hPutStrUTF8 :: !(Handle -> Text -> IO ())
