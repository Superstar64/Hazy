module Semantic.Check.Temporary.Definition2 where

import Control.Monad.ST (ST)
import qualified Core.Tree.Forall as Forall
import qualified Core.Tree.Type as Type
import Semantic.Check.Binding.Term (TermBinding (TermBinding), Type (..))
import Semantic.Check.Context (Context (..))
import Semantic.Check.Scheme (instanciate)
import Semantic.Check.Temporary.Definition (Definition)
import qualified Semantic.Check.Temporary.Definition as Definition
import Semantic.Check.Temporary.Pattern (Pattern)
import qualified Semantic.Check.Temporary.Pattern as Pattern
import Semantic.Check.Temporary.RightHandSide (RightHandSide)
import qualified Semantic.Check.Temporary.RightHandSide as RightHandSide
import qualified Semantic.Index.Table.Term as Term ((!))
import Semantic.Index.Term (Bound)
import qualified Semantic.Index.Term as Term (Index)
import Semantic.Layout (Group)
import Semantic.Scope (Environment (..), Local)
import Semantic.Shift (shift)
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.Combinators.Inferred as Inferred
import Semantic.Tree.Definition2 (Annotated, Inferred, Share, Single)
import qualified Semantic.Tree.Definition2 as Semantic
import qualified Semantic.Tree.Definition2 as Solved (Choice (..), Definition2 (..))
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

data Definition2 source mark s scope where
  Definition :: !(Definition s scope) -> Definition2 Single mark s scope
  Piece :: !(Choice s scope) -> Definition2 Single mark s scope
  Shared :: !(RightHandSide s scope) -> Definition2 Share Inferred s scope

data Choice s scope = Choice
  { index :: !(Term.Index scope),
    indexInstanciation :: !(Unify.Instanciation s scope),
    patternx :: !(Pattern s scope),
    bound :: !Bound,
    boundInstanciation :: !(Unify.Instanciation s scope)
  }

checkManual ::
  Context s (Local ':+ scopes) ->
  Unify.Type s (Local ':+ scopes) ->
  Semantic.Definition2 source Annotated Group Resolve scopes ->
  ST s (Definition2 source Annotated s (Local ':+ scopes))
checkManual context typex (Semantic.Definition definition) = do
  definition <- Definition.check context typex (shift definition)
  pure $ Definition definition
checkManual context typex (Semantic.Scoped definition) = do
  definition <- Definition.check context typex definition
  pure $ Definition definition
checkManual context@Context {termEnvironment} typex declaration = case declaration of
  Semantic.Piece Semantic.Choice {position, index, patternx, bound} -> do
    let TermBinding binding = termEnvironment Term.! shift index
    (full, indexInstanciation) <-
      binding >>= \case
        Wobbly typex -> Unify.instanciate context position typex
        Rigid scheme -> instanciate context position scheme
    patternx <- Pattern.check context (Forall.mono Type.lazy full) (shift patternx)
    forallx <- pure $ patternx Pattern.! bound
    (typex', boundInstanciation) <- Unify.instanciate context position forallx
    Unify.unify context position typex typex'
    pure $ Piece Choice {index = shift index, indexInstanciation, patternx, bound, boundInstanciation}

checkAuto ::
  Context s scopes ->
  Unify.Type s scopes ->
  Semantic.Definition2 source Inferred Group Resolve scopes ->
  ST s (Definition2 source Inferred s scopes)
checkAuto context typex (Semantic.Definition definition) = do
  definition <- Definition.check context typex definition
  pure $ Definition definition
checkAuto context typex (Semantic.Shared definition) = do
  definition <- RightHandSide.check context typex definition
  pure $ Shared definition
checkAuto context@Context {termEnvironment} typex declaration = case declaration of
  Semantic.Piece Semantic.Choice {position, index, patternx, bound} -> do
    let TermBinding binding = termEnvironment Term.! index
    (full, indexInstanciation) <-
      binding >>= \case
        Wobbly typex -> Unify.instanciate context position typex
        Rigid scheme -> instanciate context position scheme
    patternx <- Pattern.check context (Forall.mono Type.lazy full) patternx
    forallx <- pure $ patternx Pattern.! bound
    (typex', boundInstanciation) <- Unify.instanciate context position forallx
    Unify.unify context position typex typex'
    pure $ Piece Choice {index, indexInstanciation, patternx, bound, boundInstanciation}

solve ::
  Position ->
  Definition2 source mark s scope ->
  Unify.Solve s (Solved.Definition2 source mark Group Check scope)
solve position = \case
  Definition definition -> do
    definition <- Definition.solve definition
    pure $ Solved.Definition definition
  Piece Choice {index, indexInstanciation, patternx, bound, boundInstanciation} -> do
    indexInstanciation <- Unify.solveEvidence position indexInstanciation
    boundInstanciation <- Unify.solveEvidence position boundInstanciation
    patternx <- Pattern.solve patternx
    pure $
      Solved.Piece
        Solved.Choice
          { position,
            index,
            indexInstanciation = Inferred.Solved indexInstanciation,
            patternx,
            bound,
            boundInstanciation = Inferred.Solved boundInstanciation
          }
  Shared shared -> do
    shared <- RightHandSide.solve shared
    pure $ Solved.Shared shared
