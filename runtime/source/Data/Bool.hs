module Data.Bool
  ( Bool (..),
    (&&),
    (||),
    not,
    otherwise,
    bool,
  )
where

import Hazy.Prelude (placeholder)
import Prelude

bool :: a -> a -> Bool -> a
bool = placeholder
