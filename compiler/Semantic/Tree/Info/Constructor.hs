module Semantic.Tree.Info.Constructor where

import qualified Core.Tree.Type as Core
import qualified Data.Vector.Strict as Strict
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0

data ConstructorInfo scope
  = ConstructorInfo
      { levities :: !(Strict.Vector (Core.Type scope))
      }
  | Newtype
  deriving (Show)

instance Scope.Show ConstructorInfo where
  showsPrec = showsPrec

entryCount :: ConstructorInfo scope -> Int
entryCount ConstructorInfo {levities} = length levities
entryCount Newtype = 1

instance Shift0.Functor ConstructorInfo where
  map = Shift.mapDefault

instance Shift.Functor ConstructorInfo where
  map category = \case
    ConstructorInfo {levities} ->
      ConstructorInfo
        { levities = Shift.map category <$> levities
        }
    Newtype -> Newtype
