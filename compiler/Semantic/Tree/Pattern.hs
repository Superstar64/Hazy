{-# LANGUAGE_HAZY UnorderedRecords #-}

module Semantic.Tree.Pattern where

import qualified Core.Tree.Evidence as Simple
import qualified Core.Tree.Forall as Core (Forall)
import qualified Core.Tree.Instanciation as Core (Instanciation)
import Data.Foldable (toList)
import Data.Kind (Constraint, Type)
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Strict.Vector1 as Strict (Vector1)
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Semantic.Index.Constructor as Constructor (Index (..))
import Semantic.Index.Term (Bound (..))
import Semantic.Scope (Environment)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check, Resolve, Stage)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import Semantic.Tree.Info.Constructor (ConstructorInfo)
import Syntax.Position (Position)
import Syntax.StringLiteral (StringLiteral)
import Syntax.Variable (Variable)
import Prelude hiding (Bool (False, True), Bounded, Either (Left, Right), head, tail)
import qualified Prelude

data Pattern position stage scope
  = Wildcard
      { startPosition :: !position,
        typex :: !(Inferred Core.Forall stage scope),
        names :: !(Map Variable position)
      }
  | Match
      { startPosition :: !position,
        typex :: !(Inferred Core.Forall stage scope),
        names :: !(Map Variable position),
        instanciation :: !(Inferred Core.Instanciation stage scope),
        irrefutable :: !Prelude.Bool,
        match :: !(Bindings position stage scope)
      }
  deriving (Show)

instance Shift0.Functor (Pattern position stage) where
  map = Shift.mapDefault

instance Shift.Functor (Pattern position stage) where
  map category = \case
    Wildcard {startPosition, typex, names} ->
      Wildcard
        { startPosition,
          names,
          typex = Shift.map category typex
        }
    Match {startPosition, typex, names, instanciation, irrefutable, match} ->
      Match
        { startPosition,
          typex = Shift.map category typex,
          names,
          instanciation = Shift.map category instanciation,
          irrefutable,
          match = Shift.map category match
        }

data Bindings position stage scope
  = Constructor
      { constructorPosition :: !position,
        constructor :: !(Constructor.Index scope),
        patterns :: !(Strict.Vector (Pattern position stage scope)),
        failable :: !(Failable stage),
        constructorInfo :: !(Inferred ConstructorInfo stage scope)
      }
  | Record
      { constructorPosition :: !position,
        constructor :: !(Constructor.Index scope),
        fields :: !(Strict.Vector (Field position stage scope)),
        failable :: !(Failable stage),
        constructorInfo :: !(Inferred ConstructorInfo stage scope)
      }
  | Integer
      { integer :: !Integer,
        evidence :: !(Inferred Simple.Evidence stage scope),
        equal :: !(Inferred Simple.Evidence stage scope)
      }
  | Float
      { float :: !Rational,
        evidence :: !(Inferred Simple.Evidence stage scope),
        equal :: !(Inferred Simple.Evidence stage scope)
      }
  | Character
      { character :: !Char
      }
  | String
      { string :: !StringLiteral
      }
  | List
      { items :: !(Strict.Vector1 (Pattern position stage scope))
      }
  deriving (Show)

instance Shift0.Functor (Bindings position stage) where
  map = Shift.mapDefault

instance Shift.Functor (Bindings position stage) where
  map category = \case
    Constructor {constructorPosition, constructor, patterns, failable, constructorInfo} ->
      Constructor
        { constructorPosition,
          constructor = Shift.map category constructor,
          patterns = fmap (Shift.map category) patterns,
          failable,
          constructorInfo = Shift.map category constructorInfo
        }
    Record {constructorPosition, constructor, fields, failable, constructorInfo} ->
      Record
        { constructorPosition,
          constructor = Shift.map category constructor,
          fields = fmap (Shift.map category) fields,
          failable,
          constructorInfo = Shift.map category constructorInfo
        }
    Integer {integer, evidence, equal} ->
      Integer
        { integer,
          evidence = Shift.map category evidence,
          equal = Shift.map category equal
        }
    Float {float, evidence, equal} ->
      Float
        { float,
          evidence = Shift.map category evidence,
          equal = Shift.map category equal
        }
    Character {character} ->
      Character {character}
    String {string} ->
      String
        { string
        }
    List {items} ->
      List
        { items = fmap (Shift.map category) items
        }

data Failable stage where
  Exhaustive :: Failable Resolve
  Failable :: Failable Resolve
  Unused :: Failable Check

instance Show (Failable stage) where
  showsPrec _ = \case
    Exhaustive -> showString "Exhaustive"
    Failable -> showString "Failable"
    Unused -> showString "Unused"

data Field position stage scope = Field
  { index :: !Int,
    field :: !(Pattern position stage scope)
  }
  deriving (Show)

instance Shift0.Functor (Field position stage) where
  map = Shift.mapDefault

instance Shift.Functor (Field position stage) where
  map category = \case
    Field {index, field} -> Field {index, field = Shift.map category field}

lazy :: Pattern position stage scope -> Pattern position stage scope
lazy = \case
  Wildcard {startPosition, typex, names} -> Wildcard {startPosition, typex, names}
  Match {startPosition, typex, names, instanciation, match} ->
    Match
      { startPosition,
        typex,
        names,
        instanciation,
        irrefutable = Prelude.True,
        match
      }

type NeverFails :: (Type -> Stage -> Environment -> Type) -> Constraint
class NeverFails patternx where
  neverFails :: patternx position Resolve scope -> Prelude.Bool

instance NeverFails Pattern where
  neverFails = \case
    Wildcard {} -> Prelude.True
    Match {irrefutable, match}
      | irrefutable -> Prelude.True
      | otherwise -> neverFails match

instance NeverFails Bindings where
  neverFails = \case
    Constructor {failable, patterns} -> case failable of
      Exhaustive -> all neverFails patterns
      Failable -> Prelude.False
    Record {failable, fields} -> case failable of
      Exhaustive -> all neverFails fields
      Failable -> Prelude.False
    Integer {} -> Prelude.False
    Float {} -> Prelude.False
    Character {} -> Prelude.False
    String {} -> Prelude.False
    List {} -> Prelude.False

instance NeverFails Field where
  neverFails Field {field} = neverFails field

type Anonymize :: (Type -> Stage -> Environment -> Type) -> Constraint
class Anonymize patternx where
  anonymize :: patternx position resolve scope -> patternx () resolve scope

instance Anonymize Pattern where
  anonymize = \case
    Wildcard {typex, names} ->
      Wildcard {startPosition = (), typex, names = Map.map (const ()) names}
    Match {names, typex, irrefutable, instanciation, match} ->
      Match
        { startPosition = (),
          typex,
          names = Map.map (const ()) names,
          instanciation,
          irrefutable,
          match = anonymize match
        }

instance Anonymize Bindings where
  anonymize = \case
    Constructor {constructor, patterns, failable, constructorInfo} ->
      Constructor
        { constructorPosition = (),
          constructor,
          failable,
          patterns = anonymize <$> patterns,
          constructorInfo
        }
    Record {constructor, fields, failable, constructorInfo} ->
      Record
        { constructorPosition = (),
          constructor,
          failable,
          fields = anonymize <$> fields,
          constructorInfo
        }
    Integer {integer, evidence, equal} ->
      Integer {integer, evidence, equal}
    Float {float, evidence, equal} ->
      Float {float, evidence, equal}
    Character {character} ->
      Character {character}
    String {string} ->
      String {string}
    List {items} ->
      List
        { items = anonymize <$> items
        }

instance Anonymize Field where
  anonymize Field {index, field} =
    Field
      { index,
        field = anonymize field
      }

variable :: Position -> Variable -> Pattern Position Resolve scope
variable position name =
  Wildcard
    { startPosition = position,
      typex = Inferred,
      names = Map.singleton name position
    }

data Bounded scope = Bounded !Bound !Prelude.Bool !(Core.Forall scope)

instance Shift0.Functor Bounded where
  map = Shift.mapDefault

instance Shift.Functor Bounded where
  map category (Bounded bound lazy levity) = Bounded bound lazy (Shift.map category levity)

recursive :: Prelude.Bool -> Pattern position Check scope -> [Bounded scope]
recursive lazy patternx = case patternx of
  Wildcard {typex = Solved typex} -> [Bounded At lazy typex]
  Match {typex = Solved typex, match, irrefutable} ->
    Bounded At lazy typex : children (lazy || irrefutable) match

children :: Prelude.Bool -> Bindings position Check scope -> [Bounded scope]
children lazy = \case
  Constructor {patterns} -> do
    (i, patternx) <- zip [0 ..] $ toList patterns
    Bounded bound lazy levity <- recursive lazy patternx
    [Bounded (Select i bound) lazy levity]
  Record {fields} -> do
    (i, patternx) <- zip [0 ..] $ toList fields
    Bounded bound lazy levity <- recursive lazy (field patternx)
    [Bounded (Select i bound) lazy levity]
  Integer {} -> []
  Float {} -> []
  Character {} -> []
  String {} -> []
  List {items} -> do
    (i, patternx) <- zip [0 ..] $ toList items
    Bounded bound lazy levity <- recursive lazy patternx
    [Bounded (Select i bound) lazy levity]
