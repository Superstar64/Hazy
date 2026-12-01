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
approxRational = placeholder
