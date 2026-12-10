module Core.Temporary.Function where

import Core.Temporary.RightHandSide (RightHandSide)
import qualified Core.Temporary.RightHandSide as RightHandSide
import {-# SOURCE #-} qualified Core.Tree.Expression as Expression
import Core.Tree.Statements (Statements)
import qualified Core.Tree.Statements as Statements
import qualified Core.Tree.Type as Type
import qualified Core.Tree.TypeLambda as TypeLambda
import qualified Semantic.Index.Term as Term
import Semantic.Layout (Normal)
import Semantic.Scope (Environment ((:+)))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import Semantic.Shift0 (shift)
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.Alternative as Semantic (Alternative (..))
import qualified Semantic.Tree.Function as Semantic (Function (..))
import qualified Semantic.Tree.Lambda as Semantic (Lambda)
import qualified Semantic.Tree.Lambda as Semantic.Lambda
import Semantic.Tree.Pattern (Pattern)
import qualified Semantic.Tree.Pattern as Pattern

data Function scope
  = Plain {plain :: !(RightHandSide scope)}
  | Bound
      { patternx :: !(Pattern () Check scope),
        body :: !(Function (Scope.Pattern ':+ scope))
      }
  | Bind
      { patternx :: !(Pattern () Check scope),
        variable :: !(Term.Index scope),
        thenx :: !(Function (Scope.Pattern ':+ scope))
      }
  deriving (Show)

instance Shift0.Functor Function where
  map = Shift.mapDefault

instance Shift.Functor Function where
  map category = \case
    Plain {plain} ->
      Plain
        { plain = Shift.map category plain
        }
    Bound {patternx, body} ->
      Bound
        { patternx = Shift.map category patternx,
          body = Shift.map (Shift.Over category) body
        }
    Bind {patternx, variable, thenx} ->
      Bind
        { patternx = Shift.map category patternx,
          variable = Shift.map category variable,
          thenx = Shift.map (Shift.Over category) thenx
        }

class Simplify source where
  simplify :: source Normal Check scope -> Function scope

instance Simplify Semantic.Function where
  simplify = \case
    Semantic.Plain {rightHandSide} -> Plain {plain = RightHandSide.simplify rightHandSide}
    Semantic.Bound {patternx, function} ->
      Bound
        { patternx = Pattern.anonymize patternx,
          body = simplify function
        }

instance Simplify Semantic.Lambda where
  simplify = \case
    Semantic.Lambda.Plain {plain} -> Plain {plain = RightHandSide.simplify plain}
    Semantic.Lambda.Bound {parameter, body} ->
      Bound
        { patternx = Pattern.anonymize parameter,
          body = simplify body
        }

instance Simplify Semantic.Alternative where
  simplify Semantic.Alternative {parameter, rightHandSide} =
    Bound
      { patternx = Pattern.anonymize parameter,
        body =
          Plain
            { plain = RightHandSide.simplify rightHandSide
            }
      }

etaExpandable :: Function scope -> Bool
etaExpandable Plain {} = False
etaExpandable Bound {} = True
etaExpandable Bind {thenx} = etaExpandable thenx

etaExpand :: Function scope -> Function (Scope.SimpleDeclaration ':+ scope)
etaExpand = etaExpand Shift.Shift Term.SimpleDeclaration
  where
    etaExpand :: Shift.Category scope1 scope2 -> Term.Index scope2 -> Function scope1 -> Function scope2
    etaExpand category argument = \case
      Plain {plain} ->
        Plain
          { plain =
              RightHandSide.Call
                { function = Shift.map category plain,
                  argument
                }
          }
      Bound {patternx, body} ->
        Bind
          { patternx = Shift.map category patternx,
            variable = argument,
            thenx = Shift.map (Shift.Over category) body
          }
      Bind {patternx, variable, thenx} ->
        Bind
          { patternx = Shift.map category patternx,
            variable = Shift.map category variable,
            thenx = etaExpand (Shift.Over category) (shift argument) thenx
          }

desugarUnitary :: Function scope -> Statements scope
desugarUnitary = \case
  Plain {plain} -> RightHandSide.desugar plain
  Bind {patternx, variable, thenx} ->
    Statements.bind
      patternx
      (TypeLambda.monoLazy $ Expression.monoVariable Type.lazy variable)
      (desugarUnitary thenx)
  Bound {} -> error "desugarUnitary on bound"
