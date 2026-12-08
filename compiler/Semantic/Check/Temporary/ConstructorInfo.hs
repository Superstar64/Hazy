module Semantic.Check.Temporary.ConstructorInfo where

import qualified Data.Vector.Strict as Strict
import qualified Semantic.Tree.Info.Constructor as Solved
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

data ConstructorInfo s scope
  = ConstructorInfo
      { position :: !Position,
        levities :: !(Strict.Vector (Unify.Type s scope))
      }
  | Newtype

solve :: ConstructorInfo s scope -> Unify.Solve s (Solved.ConstructorInfo scope)
solve = \case
  ConstructorInfo {position, levities} -> do
    levities <- traverse (Unify.solve position) levities
    pure Solved.ConstructorInfo {levities}
  Newtype -> pure Solved.Newtype
