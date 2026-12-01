module Hazy.IO where

import Control.Monad (ap, liftM)
import Control.Monad.ST (RealWorld, ST)

newtype IO a = IO {runIO :: ST RealWorld a}

instance Functor IO where
  fmap = liftM

instance Applicative IO where
  pure x = IO (pure x)
  (<*>) = ap

instance Monad IO where
  IO m >>= f = IO (m >>= (runIO . f))

instance MonadFail IO where
  fail s = ioError (userError s)

instance (Semigroup a) => Semigroup (IO a) where
  IO a <> IO b = IO (a <> b)

instance (Monoid a) => Monoid (IO a) where
  mempty = IO mempty
