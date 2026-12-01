module Data.Enum (Enum (..), Bounded (..), enumerate) where

import Hazy.Prelude (placeholder)
import Prelude

enumerate :: (Enum a, Bounded a) => [a]
enumerate = placeholder
