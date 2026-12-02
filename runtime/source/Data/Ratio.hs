module Data.Ratio
  ( Rational,
    Ratio,
    (%),
    numerator,
    denominator,
    approxRational,
  )
where

import {-# BUILTIN #-} Hazy.Builtin
import Hazy.Helper (placeholder, reduce)

type Rational = Ratio Integer

numerator, denominator :: (Integral a) => Ratio a -> a
numerator (x :% _) = x
denominator (_ :% y) = y

(%) :: (Integral a) => a -> a -> Ratio a
x % y = reduce (x * signum y) (abs y)

approxRational :: (RealFrac a) => a -> a -> Rational
approxRational x eps = simplest (x - eps) (x + eps)
  where
    simplest x y
      | y < x = simplest y x
      | x == y = xr
      | x > 0 = simplest' n d n' d'
      | y < 0 = -simplest' (-n') d' (-n) d
      | otherwise = 0 :% 1
      where
        xr@(n :% d) = toRational x
        (n' :% d') = toRational y

    simplest' n d n' d' -- assumes 0 < n%d < n'%d'
      | r == 0 = q :% 1
      | q /= q' = (q + 1) :% 1
      | otherwise = (q * n'' + d'') :% n''
      where
        (q, r) = quotRem n d
        (q', r') = quotRem n' d'
        (n'' :% d'') = simplest' d' r' d r
