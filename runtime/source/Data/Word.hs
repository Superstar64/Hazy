module Data.Word (Word, module Data.Word) where

import {-# BUILTIN #-} Hazy.Builtin
import Hazy.Helper (placeholder)

data Word8

data Word16

data Word32

data Word64

byteSwap16 :: Word16 -> Word16
byteSwap16 = placeholder

byteSwap32 :: Word32 -> Word32
byteSwap32 = placeholder

byteSwap64 :: Word64 -> Word64
byteSwap64 = placeholder

bitReverse8 :: Word8 -> Word8
bitReverse8 = placeholder

bitReverse16 :: Word16 -> Word16
bitReverse16 = placeholder

bitReverse32 :: Word32 -> Word32
bitReverse32 = placeholder

bitReverse64 :: Word64 -> Word64
bitReverse64 = placeholder
