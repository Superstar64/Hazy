module Text.Show
  ( ShowS,
    Show (..),
    shows,
    showChar,
    showString,
    showParen,
    showListWith,
  )
where

import Hazy.Prelude (placeholder)
import Prelude

showListWith :: (a -> ShowS) -> [a] -> ShowS
showListWith = placeholder
