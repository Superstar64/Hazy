-- Work around for .hs-boot
module Core.Tree.Expression1 where

import Core.Tree.Expression (Expression (..))
import Core.Tree.Instanciation (Instanciation)
import qualified Semantic.Index.Term as Term
import Semantic.Scope (Environment (..), Pattern)
import Semantic.Shift (shift)

variable_ :: Term.Index scope -> Instanciation scope -> Expression scope
variable_ variable instanciation = Variable {variable, instanciation}

patternVariable :: Instanciation scopes -> Expression (Pattern ':+ scopes)
patternVariable = variable_ (Term.Pattern Term.At) . shift
