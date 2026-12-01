module Data.Enum (Enum (..), Bounded (..), enumerate) where

import Hazy.Helper (placeholder)

enumerate :: (Enum a, Bounded a) => [a]
enumerate = placeholder
