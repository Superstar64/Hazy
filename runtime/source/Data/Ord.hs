module Data.Ord
  ( Ord (..),
    Ordering (..),
    Down (..),
    comparing,
    clamp,
  )
where

import Hazy.Prelude (placeholder)
import Prelude

newtype Down a = Down
  { getDown :: a
  }

comparing :: (Ord a) => (b -> a) -> b -> b -> Ordering
comparing = placeholder

clamp :: (Ord a) => (a, a) -> a -> a
clamp = placeholder
