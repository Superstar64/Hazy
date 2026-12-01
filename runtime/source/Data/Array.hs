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

import Data.Ix (Ix)
import qualified Data.Ix
import Hazy.Helper (placeholder)

data Array i e

array :: (Ix i) => (i, i) -> [(i, e)] -> Array i e
array = placeholder

listArray :: (Ix i) => (i, i) -> [e] -> Array i e
listArray = placeholder

accumArray :: (Ix i) => (e -> a -> e) -> e -> (i, i) -> [(i, a)] -> Array i e
accumArray = placeholder

(!) :: (Ix i) => Array i e -> i -> e
(!) = placeholder

bounds :: Array i e -> (i, i)
bounds = placeholder

indices :: (Ix i) => Array i e -> [i]
indices = placeholder

elems :: Array i e -> [e]
elems = placeholder

assocs :: (Ix i) => Array i e -> [(i, e)]
assocs = placeholder

(//) :: (Ix i) => Array i e -> [(i, e)] -> Array i e
(//) = placeholder

accum :: (Ix i) => (e -> a -> e) -> Array i e -> [(i, a)] -> Array i e
accum = placeholder

ixmap :: (Ix i, Ix j) => (i, i) -> (i -> j) -> Array j e -> Array i e
ixmap = placeholder
