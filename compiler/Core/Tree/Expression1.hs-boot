module Core.Tree.Expression1 where

import {-# SOURCE #-} Core.Tree.Expression (Expression)
import {-# SOURCE #-} Core.Tree.Instanciation (Instanciation)
import qualified Semantic.Index.Term as Term
import Semantic.Scope (Environment (..), Pattern)

variable_ :: Term.Index scope -> Instanciation scope -> Expression scope
patternVariable :: Instanciation scopes -> Expression (Pattern ':+ scopes)
