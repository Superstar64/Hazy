module Data.Function
  ( id,
    const,
    (.),
    flip,
    ($),
    (&),
    fix,
    on,
  )
where

import Hazy.Helper (placeholder)

id :: a -> a
id x = x

const :: a -> b -> a
const x _ = x

infixr 9 .

(.) :: (b -> c) -> (a -> b) -> a -> c
f . g = \x -> f (g x)

flip :: (a -> b -> c) -> b -> a -> c
flip f x y = f y x

infixr 0 $

($) = id

infixl 1 &

(&) :: a -> (a -> b) -> b
(&) = placeholder

fix :: (a -> a) -> a
fix = placeholder

infixl 0 `on`

on :: (b -> b -> c) -> (a -> b) -> a -> a -> c
on = placeholder
