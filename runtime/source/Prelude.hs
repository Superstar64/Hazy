module Prelude
  ( Bool
      ( False,
        True
      ),
    (&&),
    (||),
    not,
    otherwise,
    Maybe
      ( Nothing,
        Just
      ),
    maybe,
    Either
      ( Left,
        Right
      ),
    either,
    Ordering
      ( LT,
        EQ,
        GT
      ),
    Char,
    String,
    fst,
    snd,
    curry,
    uncurry,
    Eq
      ( (==),
        (/=)
      ),
    Ord
      ( compare,
        (<),
        (<=),
        (>),
        (>=),
        max,
        min
      ),
    Enum
      ( succ,
        pred,
        toEnum,
        fromEnum,
        enumFrom,
        enumFromThen,
        enumFromTo,
        enumFromThenTo
      ),
    Bounded
      ( minBound,
        maxBound
      ),
    Int,
    Integer,
    Float,
    Double,
    Rational,
    Word,
    Num
      ( (+),
        (-),
        (*),
        negate,
        abs,
        signum,
        fromInteger
      ),
    Real
      ( toRational
      ),
    Integral
      ( quot,
        rem,
        div,
        mod,
        quotRem,
        divMod,
        toInteger
      ),
    Fractional
      ( (/),
        recip,
        fromRational
      ),
    Floating
      ( pi,
        exp,
        log,
        sqrt,
        (**),
        logBase,
        sin,
        cos,
        tan,
        asin,
        acos,
        atan,
        sinh,
        cosh,
        tanh,
        asinh,
        acosh,
        atanh
      ),
    RealFrac
      ( properFraction,
        truncate,
        round,
        ceiling,
        floor
      ),
    RealFloat
      ( floatRadix,
        floatDigits,
        floatRange,
        decodeFloat,
        encodeFloat,
        exponent,
        significand,
        scaleFloat,
        isNaN,
        isInfinite,
        isDenormalized,
        isNegativeZero,
        isIEEE,
        atan2
      ),
    subtract,
    even,
    odd,
    gcd,
    lcm,
    (^),
    (^^),
    fromIntegral,
    realToFrac,
    Semigroup
      ( (<>)
      ),
    Monoid
      ( mempty,
        mappend,
        mconcat
      ),
    Functor
      ( fmap,
        (<$)
      ),
    (<$>),
    Applicative
      ( pure,
        (<*>),
        liftA2,
        (*>),
        (<*)
      ),
    Monad
      ( (>>=),
        (>>),
        return
      ),
    MonadFail
      ( fail
      ),
    mapM_,
    sequence_,
    (=<<),
    Foldable
      ( foldMap,
        foldr,
        foldl,
        foldl',
        foldr1,
        foldl1,
        null,
        length,
        elem,
        maximum,
        minimum,
        sum,
        product
      ),
    Traversable
      ( traverse,
        sequenceA,
        mapM,
        sequence
      ),
    id,
    const,
    (.),
    flip,
    ($),
    until,
    asTypeOf,
    error,
    errorWithoutStackTrace,
    undefined,
    seq,
    ($!),
    map,
    (++),
    filter,
    head,
    last,
    tail,
    init,
    (!!),
    null,
    length,
    reverse,
    and,
    or,
    any,
    all,
    concat,
    concatMap,
    scanl,
    scanl1,
    scanr,
    scanr1,
    iterate,
    repeat,
    replicate,
    cycle,
    take,
    drop,
    takeWhile,
    dropWhile,
    span,
    break,
    splitAt,
    notElem,
    lookup,
    zip,
    zip3,
    zipWith,
    zipWith3,
    unzip,
    unzip3,
    lines,
    words,
    unlines,
    unwords,
    ShowS,
    Show
      ( showsPrec,
        show,
        showList
      ),
    shows,
    showChar,
    showString,
    showParen,
    ReadS,
    Read
      ( readsPrec,
        readList
      ),
    reads,
    readParen,
    read,
    lex,
    IO,
    putChar,
    putStr,
    putStrLn,
    print,
    getChar,
    getLine,
    getContents,
    interact,
    FilePath,
    readFile,
    writeFile,
    appendFile,
    readIO,
    readLn,
    IOError,
    ioError,
    userError,
  )
where

import Control.Monad ((=<<))
import Data.Bool (not, otherwise, (&&), (||))
import Data.Either (Either (Left, Right), either)
import Data.Foldable
  ( Foldable
      ( elem,
        foldMap,
        foldl,
        foldl',
        foldl1,
        foldr,
        foldr1,
        length,
        maximum,
        minimum,
        null,
        product,
        sum
      ),
    all,
    and,
    any,
    concat,
    concatMap,
    mapM_,
    notElem,
    or,
    sequence_,
  )
import Data.Function (const, flip, id, ($), (.))
import Data.Functor ((<$>))
import Data.List
  ( break,
    cycle,
    drop,
    dropWhile,
    filter,
    head,
    init,
    iterate,
    last,
    lookup,
    map,
    repeat,
    replicate,
    reverse,
    scanl,
    scanl1,
    scanr,
    scanr1,
    span,
    splitAt,
    tail,
    take,
    takeWhile,
    unzip,
    unzip3,
    zip,
    zip3,
    zipWith,
    zipWith3,
    (!!),
    (++),
  )
import Data.Maybe (Maybe (Just, Nothing), maybe)
import Data.Ratio (Rational)
import Data.String (String, lines, unlines, unwords, words)
import Data.Traversable
  ( Traversable
      ( mapM,
        sequence,
        sequenceA,
        traverse
      ),
  )
import Data.Tuple (curry, fst, snd, uncurry)
import qualified Hazy
import {-# BUILTIN #-} Hazy.Builtin
import Hazy.Helper
  ( Strict (Strict),
    numericEnumFrom,
    numericEnumFromThen,
    numericEnumFromThenTo,
    numericEnumFromTo,
    placeholder,
  )
import Hazy.IO (IO)
import Numeric (readFloat, readSigned, showFloat)
import System.IO
  ( FilePath,
    appendFile,
    getChar,
    getContents,
    getLine,
    interact,
    print,
    putChar,
    putStr,
    putStrLn,
    readFile,
    readIO,
    readLn,
    writeFile,
  )
import System.IO.Error (IOError, ioError, userError)
import Text.Read (ReadS, lex, read, readParen, reads)
import Text.Show (ShowS, showChar, showParen, showString, shows)
import Prelude ()

infixr 8 ^, ^^, **

infixr 0 $!, `seq`

class (Fractional a) => Floating a where
  pi :: a
  exp, log, sqrt :: a -> a
  (**), logBase :: a -> a -> a
  sin, cos, tan :: a -> a
  asin, acos, atan :: a -> a
  sinh, cosh, tanh :: a -> a
  asinh, acosh, atanh :: a -> a

  x ** y = exp (log x * y)
  logBase x y = log y / log x
  sqrt x = x ** 0.5
  tan x = sin x / cos x
  tanh x = sinh x / cosh x

class (Real a, Fractional a) => RealFrac a where
  properFraction :: (Integral b) => a -> (b, a)
  truncate, round :: (Integral b) => a -> b
  ceiling, floor :: (Integral b) => a -> b

  truncate x = m where (m, _) = properFraction x

  round x =
    let (n, r) = properFraction x
        m = if r < 0 then n - 1 else n + 1
     in case signum (abs r - 0.5) of
          -1 -> n
          0 -> if even n then n else m
          1 -> m

  ceiling x = if r > 0 then n + 1 else n
    where
      (n, r) = properFraction x

  floor x = if r < 0 then n - 1 else n
    where
      (n, r) = properFraction x

instance (Integral a) => RealFrac (Ratio a) where
  properFraction (x :% y) = (fromIntegral q, r :% y)
    where
      (q, r) = quotRem x y

class (RealFrac a, Floating a) => RealFloat a where
  floatRadix :: a -> Integer
  floatDigits :: a -> Int
  floatRange :: a -> (Int, Int)
  decodeFloat :: a -> (Integer, Int)
  encodeFloat :: Integer -> Int -> a
  exponent :: a -> Int
  significand :: a -> a
  scaleFloat :: Int -> a -> a
  isNaN,
    isInfinite,
    isDenormalized,
    isNegativeZero,
    isIEEE ::
      a -> Bool
  atan2 :: a -> a -> a

  exponent x = if m == 0 then 0 else n + floatDigits x
    where
      (m, n) = decodeFloat x

  significand x = encodeFloat m (-floatDigits x)
    where
      (m, _) = decodeFloat x

  scaleFloat k x = encodeFloat m (n + k)
    where
      (m, n) = decodeFloat x

  atan2 y x
    | x > 0 = atan (y / x)
    | x == 0 && y > 0 = pi / 2
    | x < 0 && y > 0 = pi + atan (y / x)
    | (x <= 0 && y < 0)
        || (x < 0 && isNegativeZero y)
        || (isNegativeZero x && isNegativeZero y) =
        -(atan2 (-y) x)
    | y == 0 && (x < 0 || isNegativeZero x) =
        pi
    | x == 0 && y == 0 = y
    | otherwise = x + y

subtract :: (Num a) => a -> a -> a
subtract = flip (-)

even, odd :: (Integral a) => a -> Bool
even n = n `rem` 2 == 0
odd = not . even

gcd :: (Integral a) => a -> a -> a
gcd 0 0 = error "Prelude.gcd: gcd 0 0 is undefined"
gcd x y = gcd' (abs x) (abs y)
  where
    gcd' x 0 = x
    gcd' x y = gcd' y (x `rem` y)

lcm :: (Integral a) => a -> a -> a
lcm _ 0 = 0
lcm 0 _ = 0
lcm x y = abs ((x `quot` (gcd x y)) * y)

(^) :: (Num a, Integral b) => a -> b -> a
x ^ 0 = 1
x ^ n | n > 0 = f x (n - 1) x
  where
    f _ 0 y = y
    f x n y = g x n
      where
        g x n
          | even n = g (x * x) (n `quot` 2)
          | otherwise = f x (n - 1) (x * y)
_ ^ _ = error "Prelude.^: negative exponent"

(^^) :: (Fractional a, Integral b) => a -> b -> a
x ^^ n = if n >= 0 then x ^ n else recip (x ^ (-n))

fromIntegral :: (Integral a, Num b) => a -> b
fromIntegral = fromInteger . toInteger

realToFrac :: (Real a, Fractional b) => a -> b
realToFrac = fromRational . toRational

seq :: a -> b -> b
seq a b = case Strict a of Strict _ -> b

($!) :: (a -> b) -> a -> b
f $! x = x `seq` f x

data Float

instance Eq Float

instance Ord Float

instance Num Float

instance Real Float

instance Fractional Float

instance Floating Float

instance RealFrac Float

instance RealFloat Float

instance Show Float where
  showsPrec p = showFloat

instance Read Float where
  readsPrec p = readSigned readFloat

data Double

instance Eq Double

instance Ord Double

instance Num Double

instance Real Double

instance Fractional Double

instance Floating Double

instance RealFrac Double

instance RealFloat Double

instance Enum Float where
  succ x = x + 1
  pred x = x - 1
  toEnum = fromIntegral
  fromEnum = fromInteger . truncate
  enumFrom = numericEnumFrom
  enumFromThen = numericEnumFromThen
  enumFromTo = numericEnumFromTo
  enumFromThenTo = numericEnumFromThenTo

instance Enum Double where
  succ x = x + 1
  pred x = x - 1
  toEnum = fromIntegral
  fromEnum = fromInteger . truncate
  enumFrom = numericEnumFrom
  enumFromThen = numericEnumFromThen
  enumFromTo = numericEnumFromTo
  enumFromThenTo = numericEnumFromThenTo

instance Show Double where
  showsPrec p = showFloat

instance Read Double where
  readsPrec p = readSigned readFloat

data Word

until :: (a -> Bool) -> (a -> a) -> a -> a
until p f x
  | p x = x
  | otherwise = until p f (f x)

asTypeOf :: a -> a -> a
asTypeOf = const

error :: String -> a
error = Hazy.error . Hazy.pack

errorWithoutStackTrace :: [Char] -> a
errorWithoutStackTrace = placeholder

undefined :: a
undefined = error "Prelude.undefined"
