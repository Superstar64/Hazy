module Core.Tree.Forall where

import qualified Core.Substitute as Substitute
import Core.Tree.Constraints (ConstraintsF (..))
import qualified Core.Tree.Constraints as Constraints
import Core.Tree.Type (TypeF)
import qualified Core.Tree.Type as Type
import qualified Core.Type.Show as Core (Show (..))
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Kind as Kind
import qualified Data.Vector.Strict as Strict
import qualified Data.Vector.Strict as Strict.Vector
import Data.Void (Void)
import Semantic.Scope (Environment (..), Local)
import qualified Semantic.Scope as Scope
import Semantic.Shift (shift)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.Scheme as Solved
import qualified Semantic.Tree.TypePattern as Solved.TypePattern

type Forall = ForallOver TypeF Void

type InstanceHeader = ForallOver Instance Void

-- todo: Having `constraints` here makes sense if `result` is a `Type` but it
-- makes less sence for binding groups. The problem is that `constraints` stores
-- levity and you'd normally want that on a per variable basis

data ForallOver typef logical scope = ForallOver
  { parameters :: !(Strict.Vector (TypeF logical scope)),
    constraints :: !(ConstraintsF logical scope),
    result :: !(typef logical (Local ':+ scope))
  }

instance (Show logical, Core.Show typef) => Scope.Show (ForallOver typef logical) where
  showsPrec = showsPrec

instance (Show logical, Core.Show typef) => Show (ForallOver typef logical scope) where
  showsPrec _ ForallOver {parameters, constraints, result} =
    foldr
      (.)
      id
      [ showString "ForallOver { parameters = ",
        shows parameters,
        showString ", constraints = ",
        shows constraints,
        showString ", result = ",
        Core.showsPrec 0 result,
        showString " }"
      ]

instance (Shift.Functor (typef logical)) => Shift0.Functor (ForallOver typef logical) where
  map = Shift.mapDefault

instance (Shift.Functor (typef logical)) => Shift.Functor (ForallOver typef logical) where
  map category ForallOver {parameters, constraints, result} =
    ForallOver
      { parameters = Shift.map category <$> parameters,
        constraints = Shift.map category constraints,
        result = Shift.map (Shift.Over category) result
      }

instance
  (logical ~ Void, Type.Substitute.Functor typef, Shift.Functor (typef Void)) =>
  Substitute.Functor (ForallOver typef logical)
  where
  map = Type.Substitute.mapDefault

instance (Type.Substitute.Functor typex) => Type.Substitute.Functor (ForallOver typex) where
  map category ForallOver {parameters, constraints, result} =
    ForallOver
      { parameters = Type.Substitute.map category <$> parameters,
        constraints = Type.Substitute.map category constraints,
        result = Type.Substitute.map (Type.Substitute.over category) result
      }

mono ::
  (Shift0.Functor (typef logical)) =>
  TypeF logical scope ->
  typef logical scope ->
  ForallOver typef logical scope
mono levity result =
  ForallOver
    { parameters = Strict.Vector.empty,
      constraints = Value {levity},
      result = shift result
    }

reinstanciate :: ForallOver typef logical scope -> ForallOver typef logical scope
reinstanciate = \case
  ForallOver {parameters, constraints, result} ->
    ForallOver
      { parameters,
        constraints = case constraints of
          Constraints constraints -> Constraints constraints
          Value {} -> Value {levity = Type.lazy},
        result
      }

simplify :: Solved.Scheme position Check scope -> Forall scope
simplify Solved.Scheme {parameters, constraints, result}
  | parameters <- fmap Solved.TypePattern.typex' parameters,
    constraints <- Constraints.simplify constraints,
    result <- Type.simplify result =
      ForallOver
        { parameters,
          constraints,
          result
        }

type Map ::
  Kind.Type ->
  ((Kind.Type) -> Environment -> Kind.Type) ->
  ((Kind.Type) -> Environment -> Kind.Type) ->
  Kind.Type
newtype Map logical typef typef' = Map (forall scope. typef logical scope -> typef' logical scope)

map :: Map logical typef typef' -> ForallOver typef logical scope -> ForallOver typef' logical scope
map (Map map) ForallOver {parameters, constraints, result} =
  ForallOver
    { parameters,
      constraints,
      result = map result
    }

type Instance :: Kind.Type -> Environment -> Kind.Type
newtype Instance logical scope = Instance (Strict.Vector (TypeF logical scope))
  deriving (Show)

instance Shift0.Functor (Instance logical) where
  map = Shift.mapDefault

instance Shift.Functor (Instance logical) where
  map category (Instance parameters) = Instance (Shift.map category <$> parameters)

instance Type.Substitute.Functor Instance where
  map category (Instance parameters) = Instance (Type.Substitute.map category <$> parameters)

instance Core.Show Instance where
  showsPrec = showsPrec
