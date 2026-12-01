module Data.Complex
  ( Complex (..),
    realPart,
    imagPart,
    mkPolar,
    cis,
    polar,
    magnitude,
    phase,
    conjugate,
  )
where

import Hazy.Helper (placeholder)

data Complex a = !a :+ !a

infix 6 :+

realPart :: Complex a -> a
realPart = placeholder

imagPart :: Complex a -> a
imagPart = placeholder

mkPolar :: (Floating a) => a -> a -> Complex a
mkPolar = placeholder

cis :: (Floating a) => a -> Complex a
cis = placeholder

polar :: (RealFloat a) => Complex a -> (a, a)
polar = placeholder

magnitude :: (RealFloat a) => Complex a -> a
magnitude = placeholder

phase :: (RealFloat a) => Complex a -> a
phase = placeholder

conjugate :: (Num a) => Complex a -> Complex a
conjugate = placeholder
