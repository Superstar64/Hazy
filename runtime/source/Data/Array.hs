module Data.Array
  ( module Data.Ix,
    Array,
    array,
    listArray,
    accumArray,
    (!),
    bounds,
    indices,
    elems,
    assocs,
    (//),
    accum,
    ixmap,
  )
where

import Data.Ix (Ix (inRange, index, range, rangeSize))
import qualified Data.Ix
import Hazy.Helper (placeholder)

-- todo: This uses the direct specification from the report which implements
-- arrays slowly with functions.

data Array i e = MkArray (i, i) (i -> e)

instance (Ix a, Eq b) => Eq (Array a b) where
  a == a' = assocs a == assocs a'

instance (Ix a, Ord b) => Ord (Array a b) where
  a <= a' = assocs a <= assocs a'

instance (Ix a, Show a, Show b) => Show (Array a b) where
  showsPrec p a =
    showParen
      (p > 10)
      ( showString "array "
          . showsPrec 11 (bounds a)
          . showChar ' '
          . showsPrec 11 (assocs a)
      )

instance (Ix a, Read a, Read b) => Read (Array a b) where
  readsPrec p =
    readParen
      (p > 10)
      ( \r ->
          [ (array b as, u)
          | ("array", s) <- lex r,
            (b, t) <- readsPrec 11 s,
            (as, u) <- readsPrec 11 t
          ]
      )

array :: (Ix i) => (i, i) -> [(i, e)] -> Array i e
array b ivs
  | any (not . inRange b . fst) ivs =
      error "Data.Array.array: out-of-range array association"
  | otherwise =
      MkArray b arr
  where
    arr j = case [v | (i, v) <- ivs, i == j] of
      [v] -> v
      [] -> error "Data.Array.!: undefined array element"
      _ -> error "Data.Array.!: multiply defined array element"

listArray :: (Ix i) => (i, i) -> [e] -> Array i e
listArray b vs = array b (zipWith (\a b -> (a, b)) (range b) vs)

accumArray :: (Ix i) => (e -> a -> e) -> e -> (i, i) -> [(i, a)] -> Array i e
accumArray f z b = accum f (array b [(i, z) | i <- range b])

(!) :: (Ix i) => Array i e -> i -> e
(!) (MkArray _ f) = f

bounds :: Array i e -> (i, i)
bounds (MkArray b _) = b

indices :: (Ix i) => Array i e -> [i]
indices = range . bounds

elems :: (Ix i) => Array i e -> [e]
elems a = [a ! i | i <- indices a]

assocs :: (Ix i) => Array i e -> [(i, e)]
assocs a = [(i, a ! i) | i <- indices a]

(//) :: (Ix i) => Array i e -> [(i, e)] -> Array i e
a // new_ivs = array (bounds a) (old_ivs ++ new_ivs)
  where
    old_ivs =
      [ (i, a ! i)
      | i <- indices a,
        i `notElem` new_is
      ]
    new_is = [i | (i, _) <- new_ivs]

accum :: (Ix i) => (e -> a -> e) -> Array i e -> [(i, a)] -> Array i e
accum f = foldl (\a (i, v) -> a // [(i, f (a ! i) v)])

ixmap :: (Ix i, Ix j) => (i, i) -> (i -> j) -> Array j e -> Array i e
ixmap b f a = array b [(i, a ! f i) | i <- range b]
