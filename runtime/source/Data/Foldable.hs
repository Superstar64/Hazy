module Data.Foldable
  ( Foldable (..),
    foldrM,
    foldlM,
    traverse_,
    for_,
    sequenceA_,
    asum,
    mapM_,
    forM_,
    sequence_,
    msum,
    concat,
    concatMap,
    and,
    or,
    any,
    all,
    maximumBy,
    minimumBy,
    notElem,
    find,
  )
where

import Control.Applicative (Alternative)
import Control.Monad (MonadPlus)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Hazy.Helper (placeholder)

infix 4 `elem`, `notElem`

class Foldable t where
  fold :: (Monoid m) => t m -> m
  fold = placeholder

  foldMap :: (Monoid m) => (a -> m) -> t a -> m
  foldMap = placeholder

  foldMap' :: (Monoid m) => (a -> m) -> t a -> m
  foldMap' = placeholder

  foldr :: (a -> b -> b) -> b -> t a -> b
  foldr = placeholder

  foldl :: (b -> a -> b) -> b -> t a -> b
  foldl f z = foldl f z . toList
    where
      foldl :: (a -> b -> a) -> a -> [b] -> a
      foldl f z [] = z
      foldl f z (x : xs) = foldl f (f z x) xs
  foldl' :: (b -> a -> b) -> b -> t a -> b
  foldl' = placeholder

  foldr1 :: (a -> a -> a) -> t a -> a
  foldr1 f = foldr1 f . toList
    where
      foldr1 :: (a -> a -> a) -> [a] -> a
      foldr1 f [x] = x
      foldr1 f (x : xs) = f x (foldr1 f xs)
      foldr1 _ [] = error "Prelude.foldr1: empty list"

  foldl1 :: (a -> a -> a) -> t a -> a
  foldl1 f = foldl1 f . toList
    where
      foldl1 :: (a -> a -> a) -> [a] -> a
      foldl1 f (x : xs) = foldl f x xs
      foldl1 _ [] = error "Prelude.foldl1: empty list"

  toList :: t a -> [a]
  toList = foldr (:) []

  null :: t a -> Bool
  null = null . toList
    where
      null :: [a] -> Bool
      null [] = True
      null (_ : _) = False

  length :: t a -> Int
  length = length . toList
    where
      length :: [a] -> Int
      length [] = 0
      length (_ : l) = 1 + length l

  elem :: (Eq a) => a -> t a -> Bool
  elem x = elem x . toList
    where
      elem :: (Eq a) => a -> [a] -> Bool
      elem x = any (== x)

  maximum :: (Ord a) => t a -> a
  maximum = maximum . toList
    where
      maximum :: (Ord a) => [a] -> a
      maximum [] = error "Prelude.maximum: empty list"
      maximum xs = foldl1 max xs

  minimum :: (Ord a) => t a -> a
  minimum = minimum . toList
    where
      minimum :: (Ord a) => [a] -> a
      minimum [] = error "Prelude.minimum: empty list"
      minimum xs = foldl1 min xs

  sum :: (Num a) => t a -> a
  sum = sum . toList
    where
      sum :: (Num a) => [a] -> a
      sum = foldl (+) 0

  product :: (Num a) => t a -> a
  product = product . toList
    where
      product :: (Num a) => [a] -> a
      product = foldl (*) 1

instance Foldable [] where
  foldr f z [] = z
  foldr f z (x : xs) = f x (foldr f z xs)

  toList = id

instance Foldable NonEmpty where
  foldr f z (x :| xs) = f x (foldr f z xs)
  toList (x :| xs) = x : xs

foldrM :: (Foldable t, Monad m) => (a -> b -> m b) -> b -> t a -> m b
foldrM = placeholder

foldlM :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldlM = placeholder

traverse_ :: (Foldable t, Applicative f) => (a -> f b) -> t a -> f ()
traverse_ = placeholder

for_ :: (Foldable t, Applicative f) => t a -> (a -> f b) -> f ()
for_ = placeholder

sequenceA_ :: (Foldable t, Applicative f) => t (f a) -> f ()
sequenceA_ = placeholder

asum :: (Foldable t, Alternative f) => t (f a) -> f a
asum = placeholder

mapM_ :: (Foldable t, Monad m) => (a -> m b) -> t a -> m ()
mapM_ f = sequence_ . map f . toList

forM_ :: (Foldable t, Monad m) => t a -> (a -> m b) -> m ()
forM_ = placeholder

sequence_ :: (Foldable t, Monad m) => t (m a) -> m ()
sequence_ = foldr (>>) (return ())

msum :: (Foldable t, MonadPlus m) => t (m a) -> m a
msum = placeholder

concat :: (Foldable t) => t [a] -> [a]
concat xss = foldr (++) [] xss

concatMap :: (Foldable t) => (a -> [b]) -> t a -> [b]
concatMap f = concat . map f . toList

and, or :: (Foldable t) => t Bool -> Bool
and = foldr (&&) True
or = foldr (||) False

any, all :: (Foldable t) => (a -> Bool) -> t a -> Bool
any p = or . map p . toList
all p = and . map p . toList

maximumBy :: (Foldable t) => (a -> a -> Ordering) -> t a -> a
maximumBy = placeholder

minimumBy :: (Foldable t) => (a -> a -> Ordering) -> t a -> a
minimumBy = placeholder

notElem :: (Foldable t, Eq a) => a -> t a -> Bool
notElem x xs = not (elem x xs)

find :: (Foldable t) => (a -> Bool) -> t a -> Maybe a
find = placeholder
