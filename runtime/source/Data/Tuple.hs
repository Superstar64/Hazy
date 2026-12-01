module Data.Tuple
  ( Solo (..),
    fst,
    snd,
    curry,
    uncurry,
    swap,
  )
where

import Hazy.Prelude (placeholder)
import Prelude

data Solo a = Solo a

swap :: (a, b) -> (b, a)
swap = placeholder
