module Data.Traversable
  ( Traversable (..),
    for,
    forM,
    mapAccumL,
    mapAccumR,
    fmapDefault,
    foldMapDefault,
  )
where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Hazy.Helper (placeholder)

class (Functor t, Foldable t) => Traversable t where
  traverse :: (Applicative f) => (a -> f b) -> t a -> f (t b)
  traverse f = sequenceA . fmap f
  sequenceA :: (Applicative f) => t (f a) -> f (t a)
  sequenceA = traverse id
  mapM :: (Monad m) => (a -> m b) -> t a -> m (t b)
  mapM = traverse
  sequence :: (Monad m) => t (m a) -> m (t a)
  sequence = sequenceA

instance Traversable [] where
  traverse f = \case
    [] -> pure []
    (x : xs) -> (:) <$> f x <*> traverse f xs

  mapM f as = sequence (map f as)
  sequence = foldr mcons (return [])
    where
      mcons p q = p >>= \x -> q >>= \y -> return (x : y)

instance Traversable NonEmpty where
  traverse f (x :| xs) = (:|) <$> f x <*> traverse f xs

for :: (Traversable t, Applicative f) => t a -> (a -> f b) -> f (t b)
for = placeholder

forM :: (Traversable t, Monad m) => t a -> (a -> m b) -> m (t b)
forM = placeholder

mapAccumL :: (Traversable t) => (s -> a -> (s, b)) -> s -> t a -> (s, t b)
mapAccumL = placeholder

mapAccumR :: (Traversable t) => (s -> a -> (s, b)) -> s -> t a -> (s, t b)
mapAccumR = placeholder

fmapDefault :: (Traversable t) => (a -> b) -> t a -> t b
fmapDefault = placeholder

foldMapDefault :: (Traversable t, Monoid m) => (a -> m) -> t a -> m
foldMapDefault = placeholder
