module Data.Text.IO
  ( readFile,
    writeFile,
    appendFile,
    hGetContents,
    hGetLine,
    hPutStr,
    hPutStrLn,
    interact,
    getContents,
    getLine,
    putStr,
    putStrLn,
  )
where

import Data.Text (Text, pack)
import Hazy (putStrLn)
import Hazy.Helper (placeholder)
import qualified Hazy.IO as Hazy
import System.IO (Handle, stdin, stdout)
import Prelude (FilePath, IO, error, (<>))

readFile :: FilePath -> IO Text
readFile = placeholder

writeFile :: FilePath -> Text -> IO ()
writeFile = placeholder

appendFile :: FilePath -> Text -> IO ()
appendFile = placeholder

hGetContents :: Handle -> IO Text
hGetContents = placeholder

hGetLine :: Handle -> IO Text
hGetLine = Hazy.hGetLineUTF8

hPutStr :: Handle -> Text -> IO ()
hPutStr = Hazy.hPutStrUTF8

hPutStrLn :: Handle -> Text -> IO ()
hPutStrLn = placeholder

interact :: (Text -> Text) -> IO ()
interact = placeholder

getContents :: IO Text
getContents = placeholder

getLine :: IO Text
getLine = hGetLine stdin

putStr :: Text -> IO ()
putStr = hPutStr stdout

putStrLn :: Text -> IO ()
putStrLn text = putStr (text <> pack "\n")
