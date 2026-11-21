module Semantic.Tree.Statements where

import qualified Core.Tree.Evidence as Simple (Evidence)
import qualified Core.Tree.Type as Core
import Semantic.Connect (Connect (..))
import Semantic.FreeVariables (FreeTermVariables (..))
import qualified Semantic.FreeVariables as FreeVariables
import Semantic.Scope (Environment ((:+)))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import {-# SOURCE #-} qualified Semantic.Tree.Declarations as Declarations
import {-# SOURCE #-} Semantic.Tree.Expression (Expression)
import Semantic.Tree.Pattern (Pattern)
import Syntax.Position (Position)

data Syntax
  = Guard
  | Do
  | Comprehension

type Guard = 'Guard

type Do = 'Do

type Comprehension = 'Comprehension

data Statements syntax layout stage scope
  = Done
      { startPosition :: !Position,
        done :: !(Expression layout stage scope)
      }
  | Run
      { startPosition :: !Position,
        evidence :: !(Inferred (Evidence syntax) stage scope),
        effect :: !(Expression layout stage scope),
        after :: !(Statements syntax layout stage scope)
      }
  | Bind
      { startPosition :: !Position,
        evidence :: !(Inferred (Evidence syntax) stage scope),
        patternx :: !(Pattern Position stage scope),
        effect :: !(Expression layout stage scope),
        thenx :: !(Statements syntax layout stage (Scope.Pattern ':+ scope)),
        fail :: !Bool
      }
  | Let
      { startPosition :: !Position,
        declarations :: !(Declarations.Local layout stage scope),
        body :: !(Statements syntax layout stage (Scope.Declaration ':+ scope))
      }
  deriving (Show)

instance Shift0.Functor (Statements syntax layout stage) where
  map = Shift.mapDefault

instance Shift.Functor (Statements syntax layout stage) where
  map category = \case
    Done {startPosition, done} ->
      Done
        { startPosition,
          done = Shift.map category done
        }
    Run {startPosition, evidence, effect, after} ->
      Run
        { startPosition,
          evidence = Shift.map category evidence,
          effect = Shift.map category effect,
          after = Shift.map category after
        }
    Bind {startPosition, evidence, patternx, effect, thenx, fail} ->
      Bind
        { startPosition,
          evidence = Shift.map category evidence,
          patternx = Shift.map category patternx,
          effect = Shift.map category effect,
          thenx = Shift.map (Shift.Over category) thenx,
          fail
        }
    Let {startPosition, declarations, body} ->
      Let
        { startPosition,
          declarations = Shift.map category declarations,
          body = Shift.map (Shift.Over category) body
        }

instance FreeTermVariables (Statements syntax) where
  freeTermVariables target = \case
    Done {done} -> freeTermVariables target done
    Run {effect, after} ->
      concat
        [ freeTermVariables target effect,
          freeTermVariables target after
        ]
    Bind {effect, thenx} ->
      concat
        [ freeTermVariables target effect,
          freeTermVariables (FreeVariables.Over target) thenx
        ]
    Let {declarations, body} ->
      concat
        [ freeTermVariables target declarations,
          freeTermVariables (FreeVariables.Over target) body
        ]

instance Connect (Statements syntax) where
  connect = \case
    Done {startPosition, done} ->
      Done
        { startPosition,
          done = connect done
        }
    Run {startPosition, effect, after} ->
      Run
        { startPosition,
          evidence = Inferred,
          effect = connect effect,
          after = connect after
        }
    Bind {startPosition, patternx, effect, thenx, fail} ->
      Bind
        { startPosition,
          evidence = Inferred,
          patternx,
          effect = connect effect,
          thenx = connect thenx,
          fail
        }
    Let {startPosition, declarations, body} ->
      Let
        { startPosition,
          declarations = connect declarations,
          body = connect body
        }
  seperate = \case
    Done {startPosition, done} ->
      Done
        { startPosition,
          done = seperate done
        }
    Run {startPosition, evidence, effect, after} ->
      Run
        { startPosition,
          evidence,
          effect = seperate effect,
          after = seperate after
        }
    Bind {startPosition, evidence, patternx, effect, thenx, fail} ->
      Bind
        { startPosition,
          evidence,
          patternx,
          effect = seperate effect,
          thenx = seperate thenx,
          fail
        }
    Let {startPosition, declarations, body} ->
      Let
        { startPosition,
          declarations = seperate declarations,
          body = seperate body
        }

data Evidence syntax scope where
  Bool :: Evidence Guard scope
  Monad :: !(Simple.Evidence scope) -> !(Core.Type scope) -> !(Core.Type scope) -> Evidence Do scope
  List :: !(Core.Type scope) -> !(Core.Type scope) -> Evidence Comprehension scope

instance Show (Evidence syntax scope) where
  showsPrec d = \case
    Bool -> showString "Bool"
    Monad evidence effectType afterType ->
      showParen (d > 10) $
        showString "Monad "
          . showsPrec 11 evidence
          . showString " "
          . showsPrec 11 effectType
          . showString " "
          . showsPrec 11 afterType
    List effectType afterType ->
      showString "List"
        . showString " "
        . showsPrec 11 effectType
        . showString " "
        . showsPrec 11 afterType

instance Scope.Show (Evidence syntax) where
  showsPrec = showsPrec

instance Shift0.Functor (Evidence syntax) where
  map = Shift.mapDefault

instance Shift.Functor (Evidence syntax) where
  map category = \case
    Bool -> Bool
    Monad evidence effectType afterType ->
      Monad
        (Shift.map category evidence)
        (Shift.map category effectType)
        (Shift.map category afterType)
    List effectType afterType ->
      List
        (Shift.map category effectType)
        (Shift.map category afterType)
