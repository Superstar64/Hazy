module Numeric
  ( showSigned,
    showIntAtBase,
    showInt,
    showBin,
    showHex,
    showOct,
    showEFloat,
    showFFloat,
    showGFloat,
    showFFloatAlt,
    showGFloatAlt,
    showFloat,
    showHFloat,
    floatToDigits,
    readSigned,
    readInt,
    readBin,
    readDec,
    readOct,
    readHex,
    readFloat,
    lexDigits,
    fromRat,
    Floating,
  )
where

import Hazy.Helper (placeholder)

showSigned :: (Real a) => (a -> ShowS) -> Int -> a -> ShowS
showSigned f d x
  | x >= 0 = f x
  | otherwise = showParen (d > 6) $ showString "-" . f (-x)

showIntAtBase :: (Integral a) => a -> (Int -> Char) -> a -> ShowS
showIntAtBase = placeholder

showInt :: (Integral a) => a -> ShowS
showInt 0 = showString "0"
showInt x
  | x < 0 = error "Numeric: showInt doesn't work with negative numbers"
  | otherwise = \string -> reverse (digits x) ++ string
  where
    digits 0 = []
    digits x = digit (x `rem` 10) : digits (x `quot` 10)

    digit = \case
      0 -> '0'
      1 -> '1'
      2 -> '2'
      3 -> '3'
      4 -> '4'
      5 -> '5'
      6 -> '6'
      7 -> '7'
      8 -> '8'
      9 -> '9'
      _ -> error "Numeric.showInt: (`quot` 10) not in 0-9 range"

showBin :: (Integral a) => a -> ShowS
showBin = placeholder

showHex :: (Integral a) => a -> ShowS
showHex = placeholder

showOct :: (Integral a) => a -> ShowS
showOct = placeholder

showEFloat :: (RealFloat a) => Maybe Int -> a -> ShowS
showEFloat = placeholder

showFFloat :: (RealFloat a) => Maybe Int -> a -> ShowS
showFFloat = placeholder

showGFloat :: (RealFloat a) => Maybe Int -> a -> ShowS
showGFloat = placeholder

showFFloatAlt :: (RealFloat a) => Maybe Int -> a -> ShowS
showFFloatAlt = placeholder

showGFloatAlt :: (RealFloat a) => Maybe Int -> a -> ShowS
showGFloatAlt = placeholder

showFloat :: (RealFloat a) => a -> ShowS
showFloat = placeholder

showHFloat :: (RealFloat a) => a -> ShowS
showHFloat = placeholder

floatToDigits :: (RealFloat a) => Integer -> a -> ([Int], Int)
floatToDigits = placeholder

readSigned :: (Real a) => ReadS a -> ReadS a
readSigned f = readParen False $ \string -> case lex string of
  [("-", string)] -> [(-n, str) | (n, str) <- f string]
  _ -> f string

readInt :: (Num a) => a -> (Char -> Bool) -> (Char -> Int) -> ReadS a
readInt = placeholder

readBin :: (Eq a, Num a) => ReadS a
readBin = placeholder

readDec :: (Eq a, Num a) => ReadS a
readDec string = do
  (digits, string) <- lexDigits string
  let number = \case
        (digit : digits) -> base + 10 * number digits
          where
            base = case digit of
              '0' -> 0
              '1' -> 1
              '2' -> 2
              '3' -> 3
              '4' -> 4
              '5' -> 5
              '6' -> 6
              '7' -> 7
              '8' -> 8
              '9' -> 9
        [] -> 0
  [(number (reverse digits), string)]

readOct :: (Eq a, Num a) => ReadS a
readOct = placeholder

readHex :: (Eq a, Num a) => ReadS a
readHex = placeholder

readFloat :: (RealFrac a) => ReadS a
readFloat = placeholder

lexDigits :: ReadS String
lexDigits = \case
  (n : string) | n >= '0' && n <= '9' -> do
    let lexDigits = \case
          (n : string) | n >= '0' && n <= '9' -> do
            (ns, string) <- lexDigits string
            [(n : ns, string)]
          string -> [("", string)]
    (ns, string) <- lexDigits string
    [(n : ns, string)]
  _ -> []

fromRat :: (RealFloat a) => Rational -> a
fromRat = placeholder
