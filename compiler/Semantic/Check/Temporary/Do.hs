module Semantic.Check.Temporary.Do where

import Control.Monad.ST (ST)
import qualified Core.Tree.Forall as Forall
import Core.Tree.Type ((#), (-#>))
import qualified Core.Tree.Type as Core
import qualified Core.Tree.Type as Type
import qualified Core.Type.Substitute as Type.Substitute
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Go.Declarations as Declarations
import {-# SOURCE #-} Semantic.Check.Temporary.Expression (Expression)
import {-# SOURCE #-} qualified Semantic.Check.Temporary.Expression as Expression
import Semantic.Check.Temporary.Pattern (Pattern)
import qualified Semantic.Check.Temporary.Pattern as Pattern
import qualified Semantic.Index.Type2 as Type2
import Semantic.Layout (Group)
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import qualified Semantic.Tree.Declarations as Proper.Declarations
import qualified Semantic.Tree.Pattern as Semantic.Pattern
import qualified Semantic.Tree.Statements as Semantic
import qualified Semantic.Tree.Statements as Solved
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

data Do s scope
  = Done
      { startPosition :: !Position,
        done :: !(Expression s scope)
      }
  | Run
      { startPosition :: !Position,
        evidence :: !(Unify.Evidence s scope),
        effectType :: !(Unify.Type s scope),
        afterType :: !(Unify.Type s scope),
        effect :: !(Expression s scope),
        after :: !(Do s scope)
      }
  | Bind
      { startPosition :: !Position,
        patternx :: !(Pattern s scope),
        evidence :: !(Unify.Evidence s scope),
        effectType :: !(Unify.Type s scope),
        afterType :: !(Unify.Type s scope),
        effect :: !(Expression s scope),
        thenx :: !(Do s (Scope.Pattern ':+ scope)),
        fail :: !Bool
      }
  | Let
      { startPosition :: !Position,
        declarations :: !(Unify.Solve s (Proper.Declarations.Local Group Check scope)),
        body :: !(Do s (Scope.Declaration ':+ scope))
      }

check ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.Statements Semantic.Do Group Resolve scope ->
  ST s (Do s scope)
check context typex = \case
  Semantic.Done {startPosition, done} -> do
    done <- Expression.check context typex done
    pure Done {startPosition, done}
  Semantic.Run {startPosition, effect, after} -> do
    monad <- Unify.fresh $ Core.typex -#> Core.typex
    evidence <- Unify.constrain context startPosition Type2.Monad monad
    ignore <- Unify.fresh Core.typex
    kept <- Unify.fresh Core.typex
    Unify.unify context startPosition (monad # kept) typex
    effect <- Expression.check context (monad # ignore) effect
    after <- check context typex after
    let effectType = ignore
        afterType = kept
    pure Run {startPosition, evidence, effectType, afterType, effect, after}
  Semantic.Bind {startPosition, patternx, effect, thenx} -> do
    monad <- Unify.fresh $ Core.typex -#> Core.typex
    input <- Unify.fresh Core.typex
    output <- Unify.fresh Core.typex
    let neverFail = Semantic.Pattern.neverFails patternx
        classx
          | neverFail = Type2.Monad
          | otherwise = Type2.MonadFail
    evidence <- Unify.constrain context startPosition classx monad
    Unify.unify context startPosition (monad # output) typex
    patternx <- Pattern.check context (Forall.mono Type.lazy input) patternx
    effect <- Expression.check context (monad # input) effect
    thenx <- check (Pattern.augment patternx context) (Type.Substitute.shift $ monad # output) thenx
    let fail = not neverFail
        effectType = input
        afterType = output
    pure Bind {startPosition, patternx, evidence, effectType, afterType, effect, thenx, fail}
  Semantic.Let {startPosition, declarations, body} -> do
    context Declarations.:& declarations <- Declarations.check context declarations
    body <- check context (Type.Substitute.shift typex) body
    pure Let {startPosition, declarations, body}

solve :: Do s scope -> Unify.Solve s (Solved.Statements Solved.Do Group Check scope)
solve = \case
  Done {startPosition, done} -> do
    done <- Expression.solve done
    pure Solved.Done {startPosition, done}
  Run {startPosition, evidence, effectType, afterType, effect, after} -> do
    evidence <- Unify.solveEvidence startPosition evidence
    effect <- Expression.solve effect
    after <- solve after
    effectType <- Unify.solve startPosition effectType
    afterType <- Unify.solve startPosition afterType
    pure
      Solved.Run
        { startPosition,
          evidence = Solved $ Semantic.Monad evidence effectType afterType,
          effect,
          after
        }
  Bind {startPosition, patternx, evidence, effectType, afterType, effect, thenx, fail} -> do
    patternx <- Pattern.solve patternx
    evidence <- Unify.solveEvidence startPosition evidence
    effect <- Expression.solve effect
    thenx <- solve thenx
    effectType <- Unify.solve startPosition effectType
    afterType <- Unify.solve startPosition afterType
    pure
      Solved.Bind
        { startPosition,
          patternx,
          evidence = Solved $ Semantic.Monad evidence effectType afterType,
          effect,
          thenx,
          fail
        }
  Let {startPosition, declarations, body} -> do
    declarations <- declarations
    body <- solve body
    pure Solved.Let {startPosition, declarations, body}
