module Semantic.Check.Instanciate.Entry where

import Control.Monad.ST (ST)
import Core.Tree.Entry (Entry, EntryF (..))
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Vector.Strict as Strict
import {-# SOURCE #-} Semantic.Check.Context (Context)
import qualified Semantic.Check.Mask as Mask
import Semantic.Scope (Environment (..), Local)
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

type EntryInstance s scope = EntryF (Unify.Logical s scope) scope

instanciate :: Strict.Vector (Unify.Type s scope) -> Entry (Local ':+ scope) -> EntryInstance s scope
instanciate fresh Entry {entry, levity} =
  Entry
    { entry = Type.Substitute.substitute fresh entry,
      levity = Type.Substitute.substitute fresh levity
    }

mark :: Context s scope -> Position -> EntryInstance s scope -> ST s ()
mark context position Entry {levity} =
  Unify.mark context position Mask.Known levity
