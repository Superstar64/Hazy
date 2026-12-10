module Semantic.Check.Temporary.Statements where

import Control.Monad.ST (ST)
import qualified Core.Tree.Forall as Forall
import qualified Core.Tree.Type as Core
import qualified Core.Tree.Type as Type
import qualified Core.Type.Substitute as Type.Substitute
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Go.Declarations as Declarations
import {-# SOURCE #-} Semantic.Check.Temporary.Expression (Expression)
import {-# SOURCE #-} qualified Semantic.Check.Temporary.Expression as Expression
import Semantic.Check.Temporary.Pattern (Pattern)
import qualified Semantic.Check.Temporary.Pattern as Pattern
import Semantic.Layout (Group)
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope (Declaration, Pattern)
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import qualified Semantic.Tree.Declarations as Proper.Declarations
import qualified Semantic.Tree.Statements as Semantic
import qualified Semantic.Tree.Statements as Solved
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

data Statements s scope
  = Done
      { startPosition :: !Position,
        done :: !(Expression s scope)
      }
  | Run
      { startPosition :: !Position,
        effect :: !(Expression s scope),
        after :: !(Statements s scope)
      }
  | Bind
      { startPosition :: !Position,
        patternx :: !(Pattern s scope),
        effect :: !(Expression s scope),
        thenx :: !(Statements s (Scope.Pattern ':+ scope)),
        fail :: !Bool
      }
  | Let
      { startPosition :: !Position,
        declarations :: !(Unify.Solve s (Proper.Declarations.Local Group Check scope)),
        body :: !(Statements s (Scope.Declaration ':+ scope))
      }

check ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.Statements Semantic.Guard Group Resolve scope ->
  ST s (Statements s scope)
check context typex = \case
  Semantic.Done {startPosition, done} -> do
    done <- Expression.check context typex done
    pure Done {startPosition, done}
  Semantic.Run {startPosition, effect, after} -> do
    effect <- Expression.check context Core.bool effect
    after <- check context typex after
    pure Run {startPosition, effect, after}
  Semantic.Bind {startPosition, patternx, effect, thenx, fail} -> do
    binder <- Unify.fresh Core.typex
    patternx <- Pattern.check context (Forall.mono Type.lazy binder) patternx
    effect <- Expression.check context binder effect
    thenx <- check (Pattern.augment patternx context) (Type.Substitute.shift typex) thenx
    pure Bind {startPosition, patternx, effect, thenx, fail}
  Semantic.Let {startPosition, declarations, body} -> do
    context Declarations.:& declarations <- Declarations.check context declarations
    body <- check context (Type.Substitute.shift typex) body
    pure Let {startPosition, declarations, body}

solve :: Statements s scope -> Unify.Solve s (Solved.Statements Solved.Guard Group Check scope)
solve Done {startPosition, done} = do
  done <- Expression.solve done
  pure $ Solved.Done {startPosition, done}
solve (Run startPosition expression statements) = do
  effect <- Expression.solve expression
  after <- solve statements
  pure $
    Solved.Run
      { startPosition,
        evidence = Solved Semantic.Bool,
        effect,
        after
      }
solve Bind {startPosition, patternx, effect, thenx, fail} = do
  patternx <- Pattern.solve patternx
  effect <- Expression.solve effect
  thenx <- solve thenx
  pure $
    Solved.Bind
      { startPosition,
        patternx,
        evidence = Solved Semantic.Bool,
        effect,
        thenx,
        fail
      }
solve (Let startPosition declarations statements) = do
  declarations <- declarations
  body <- solve statements
  pure $
    Solved.Let
      { startPosition,
        declarations,
        body
      }
