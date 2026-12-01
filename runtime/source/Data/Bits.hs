module Data.Bits
  ( Bits (..),
    FiniteBits (..),
    bitDefault,
    testBitDefault,
    popCountDefault,
    toIntegralSized,
    oneBits,
    (.^.),
    (.>>.),
    (.<<.),
    (!>>.),
    (!<<.),
    And (..),
    Ior (..),
    Xor (..),
    Iff (..),
  )
where

import Hazy.Helper (placeholder)

infixl 7 .&.

infixl 5 .|.

infixl 6 `xor`

infixl 8 `rotate`, `shiftL`, `shiftR`, `rotateL`, `rotateR`

class (Eq a) => Bits a where
  (.&.) :: a -> a -> a
  (.|.) :: a -> a -> a
  xor :: a -> a -> a
  complement :: a -> a
  shift :: a -> Int -> a
  rotate :: a -> Int -> a
  zeroBits :: a
  bit :: Int -> a
  setBit :: a -> Int -> a
  clearBit :: a -> Int -> a
  complementBit :: a -> Int -> a
  testBit :: a -> Int -> Bool
  bitSizeMaybe :: a -> Maybe Int
  bitSize :: a -> Int
  isSigned :: a -> Bool
  shiftL :: a -> Int -> a
  unsafeShiftL :: a -> Int -> a
  shiftR :: a -> Int -> a
  unsafeShiftR :: a -> Int -> a
  rotateL :: a -> Int -> a
  rotateR :: a -> Int -> a
  popCount :: a -> Int

class (Bits b) => FiniteBits b where
  finiteBitSize :: b -> Int
  countLeadingZeros :: b -> Int
  countTrailingZeros :: b -> Int

bitDefault :: (Bits a, Num a) => Int -> a
bitDefault = placeholder

testBitDefault :: (Bits a, Num a) => a -> Int -> Bool
testBitDefault = placeholder

popCountDefault :: (Bits a, Num a) => a -> Int
popCountDefault = placeholder

toIntegralSized :: (Integral a, Integral b, Bits a, Bits b) => a -> Maybe b
toIntegralSized = placeholder

oneBits :: (FiniteBits a) => a
oneBits = placeholder

infixl 6 .^.

infixl 8 .>>., .<<., !>>., !<<.

(.^.) :: (Bits a) => a -> a -> a
(.^.) = placeholder

(.>>.) :: (Bits a) => a -> Int -> a
(.>>.) = placeholder

(.<<.) :: (Bits a) => a -> Int -> a
(.<<.) = placeholder

(!>>.) :: (Bits a) => a -> Int -> a
(!>>.) = placeholder

(!<<.) :: (Bits a) => a -> Int -> a
(!<<.) = placeholder

newtype And a = And
  { getAnd :: a
  }

newtype Ior a = Ior
  { getIor :: a
  }

newtype Xor a = Xor
  { getXor :: a
  }

newtype Iff a = Iff
  { getIff :: a
  }
