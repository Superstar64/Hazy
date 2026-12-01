module Data.String
  ( String,
    IsString (..),
    lines,
    words,
    unlines,
    unwords,
  )
where

import Prelude

class IsString a where
  fromString :: String -> a
