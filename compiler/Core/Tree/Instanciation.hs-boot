{-# LANGUAGE RoleAnnotations #-}

module Core.Tree.Instanciation where

import qualified Core.Evidence.Substitute as Evidence.Substitute
import qualified Core.Substitute as Substitute
import {-# SOURCE #-} Core.Tree.Evidence (EvidenceF)
import Core.Tree.Type (TypeF)
import qualified Data.Vector.Strict as Strict
import Data.Void (Void)
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0

type Instanciation = InstanciationF Void Void

data InstanciationF logicalEvidence logicalType scope
  = !(Strict.Vector (TypeF logicalType scope)) ::<> !(StrategyF logicalEvidence logicalType scope)

instance (Show logicalEvidence, Show logicalType) => Show (InstanciationF logicalEvidence logicalType scope)

infix 5 ::<>

data StrategyF logicalEvidence logicalType scope
  = Instanciation !(Strict.Vector (EvidenceF logicalEvidence logicalType scope))
  | Mono
      { levity :: !(TypeF logicalType scope)
      }

instance (Show logicalEvidence, Show logicalType) => Show (StrategyF logicalEvidence logicalType scope)

instance Shift0.Functor (InstanciationF logicalEvidence logicalType)

instance Shift.Functor (InstanciationF logicalEvidence logicalType)

instance
  (logicalEvidence ~ Void, logicalType ~ Void) =>
  Substitute.Functor (InstanciationF logicalEvidence logicalType)

instance Evidence.Substitute.Functor InstanciationF

instance
  (Show logicalEvidence, Show logicalType) =>
  Scope.Show (StrategyF logicalEvidence logicalType)

instance Shift0.Functor (StrategyF logicalEvidence logicalType)

instance Shift.Functor (StrategyF logicalEvidence logicalType)

instance
  (logicalEvidence ~ Void, logicalType ~ Void) =>
  Substitute.Functor (StrategyF logicalEvidence logicalType)

instance Evidence.Substitute.Functor StrategyF
