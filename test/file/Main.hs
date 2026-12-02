module Main where

import System.IO

main = do
  input <- openFile "input" ReadMode
  output <- openFile "output" WriteMode
  line <- hGetLine input
  let transform :: Char -> Char
      transform c = toEnum (fromEnum c - 48)
  hPutStrLn output (map transform line)
  hClose input
  hClose output
