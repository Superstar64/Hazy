module Data.Functor.Identity (Identity (..)) where

import Hazy.Helper (placeholder)

newtype Identity a = Identity
  { runIdentity :: a
  }
