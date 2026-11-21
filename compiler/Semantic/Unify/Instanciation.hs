module Semantic.Unify.Instanciation where

import Control.Monad.ST (ST)
import Core.Tree.Instanciation (InstanciationF (..), StrategyF (..))
import Data.Foldable (toList)
import qualified Data.Vector.Strict as Strict.Vector
import {-# SOURCE #-} Semantic.Check.Context (Context)
import Semantic.Scope (Environment (..))
import {-# SOURCE #-} Semantic.Unify.Evidence (Logical)
import {-# SOURCE #-} qualified Semantic.Unify.Evidence as Evidence
import {-# SOURCE #-} qualified Semantic.Unify.Type as Type
import Syntax.Position (Position)

type Instanciation s scope = InstanciationF (Logical s scope) (Type.Logical s scope) scope

unify :: Context s scope -> Position -> Instanciation s scope -> Instanciation s scope -> ST s ()
unify context position (parameters ::<> strategy) (parameters' ::<> strategy') = do
  sequence $ zipWith (Type.unify context position) (toList parameters) (toList parameters')
  let unifyStrategy (Instanciation instanciation) (Instanciation instanciation') =
        sequence_ $ Strict.Vector.zipWith (Evidence.unify context position) instanciation instanciation'
      unifyStrategy Mono {levity = levity1} Mono {levity = levity2} = do
        Type.unify context position levity1 levity2
      unifyStrategy _ _ = error "unify instanciation can't fail"
  unifyStrategy strategy strategy'

unshift ::
  Context s (scope ':+ scopes) ->
  Position ->
  Instanciation s (scope ':+ scopes) ->
  ST s (Instanciation s scopes)
unshift context position (parameters ::<> strategy) = do
  parameters <- traverse (Type.unshift context position) parameters
  strategy <- case strategy of
    Instanciation instanciation ->
      Instanciation <$> traverse (Evidence.unshift context position) instanciation
    Mono {levity} -> do
      levity <- Type.unshift context position levity
      pure Mono {levity}
  pure $ parameters ::<> strategy
