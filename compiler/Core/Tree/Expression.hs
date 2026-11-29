module Core.Tree.Expression where

import {-# SOURCE #-} qualified Builtin.Applicative as Applicative
import {-# SOURCE #-} qualified Builtin.Eq as Eq
import {-# SOURCE #-} qualified Builtin.Fractional as Fractional
import {-# SOURCE #-} qualified Builtin.Monad as Monad
import {-# SOURCE #-} qualified Builtin.MonadFail as MonadFail
import {-# SOURCE #-} qualified Builtin.Num as Num
import {-# SOURCE #-} qualified Builtin.Ord as Ord
import {-# SOURCE #-} qualified Builtin.Semigroup as Semigroup
import qualified Core.Substitute as Substitute
import {-# SOURCE #-} Core.Temporary.Definition (Definition (Definition))
import {-# SOURCE #-} qualified Core.Temporary.Definition as Definition
import Core.Temporary.Function (Function (Bound))
import qualified Core.Temporary.Function as Function
import qualified Core.Temporary.RightHandSide as RightHandSide
import qualified Core.Tree.Class as Class
import {-# SOURCE #-} qualified Core.Tree.Declaration as Declaration
import {-# SOURCE #-} Core.Tree.Declarations (Declarations)
import {-# SOURCE #-} qualified Core.Tree.Declarations as Declarations
import Core.Tree.Evidence (Evidence)
import qualified Core.Tree.Evidence as Evidence
import Core.Tree.Instanciation (Instanciation, StrategyF (..))
import qualified Core.Tree.Instanciation as Instanciation
import Core.Tree.Statements (Statements)
import qualified Core.Tree.Statements as Statements
import Core.Tree.Type (Type)
import qualified Core.Tree.Type as Type
import Core.Tree.TypeLambda (TypeLambda)
import qualified Core.Tree.TypeLambda as TypeLambda
import Data.Foldable (toList)
import qualified Data.Kind
import Data.List.Reverse (List (..))
import qualified Data.List.Reverse as Reverse
import Data.Ratio (denominator, numerator)
import qualified Data.Strict.Maybe as Strict (Maybe (..))
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Evidence as Index.Evidence
import qualified Semantic.Index.Method as Method
import qualified Semantic.Index.Selector as Selector (Index (..))
import qualified Semantic.Index.Term as Term
import qualified Semantic.Index.Type2 as Type2
import Semantic.Layout (Normal)
import Semantic.Scope (Environment ((:+)))
import qualified Semantic.Scope as Scope
import Semantic.Shift (Category (Shift), shift)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.CallHead as Semantic (CallHead (..))
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import qualified Semantic.Tree.Declarations as Semantic.Declarations
import qualified Semantic.Tree.Definition as Semantic (Definition)
import Semantic.Tree.Expression (Explicit (Known))
import qualified Semantic.Tree.Expression as Semantic (Expression (..), Field (..))
import qualified Semantic.Tree.Info.Constructor as Semantic (ConstructorInfo (..))
import qualified Semantic.Tree.Info.Constructor as Semantic.ConstructorInfo
import Semantic.Tree.Info.Entry (EntryInfo (..))
import Semantic.Tree.Info.Method (MethodInfo (..))
import qualified Semantic.Tree.Info.Selector as Semantic (Select (..), SelectorInfo (Disjoint, Uniform))
import qualified Semantic.Tree.Info.Selector as Semantic.Selector
import Semantic.Tree.Info.Update (Update (..))
import qualified Semantic.Tree.Info.Update as Semantic (UpdateInfo (..))
import qualified Semantic.Tree.Info.Update as Semantic.Update
import Semantic.Tree.Pattern (anonymize)
import qualified Semantic.Tree.Pattern as Pattern
import qualified Semantic.Tree.Pattern as Semantic (Pattern)
import qualified Semantic.Tree.RightHandSide as Semantic (RightHandSide)
import qualified Semantic.Tree.Statements as Semantic (Evidence, Statements, Syntax)
import qualified Semantic.Tree.Statements as Semantic.Statements
import qualified Syntax.StringLiteral as StringLiteral
import Prelude hiding (compare, fail)

data Expression scope
  = Variable
      { variable :: !(Term.Index scope),
        instanciation :: !(Instanciation scope)
      }
  | Constructor
      { constructor :: !(Constructor.Index scope),
        arguments :: !(Strict.Vector (TypeLambda scope))
      }
  | Selector
      { selector :: !(Selector.Index scope),
        argument :: !(Expression scope),
        instanciation :: !(Instanciation scope)
      }
  | Method
      { method :: !(Method.Index scope),
        evidence :: !(Evidence scope),
        instanciation :: !(Instanciation scope),
        constraintCount :: !Int
      }
  | Integer
      { integer :: !Integer
      }
  | Character
      { character :: !Char
      }
  | Let
      { declarations :: !(Declarations (Scope.Declaration ':+ scope)),
        letBody :: !(Expression (Scope.Declaration ':+ scope))
      }
  | Lambda
      { body :: !(Expression (Scope.SimpleDeclaration ':+ scope))
      }
  | Call
      { function :: !(Expression scope),
        argument :: !(Expression scope)
      }
  | Join
      { statements :: !(Statements scope)
      }
  | Wrap
      { newtypex :: !(Type2.Index scope),
        wrapped :: !(TypeLambda scope)
      }
  | Unwrap
      { newtypex :: !(Type2.Index scope),
        expression :: !(Expression scope),
        instanciation :: !(Instanciation scope)
      }
  deriving (Show)

instance Scope.Show Expression where
  showsPrec = showsPrec

instance Shift0.Functor Expression where
  map = Shift.mapDefault

instance Shift.Functor Expression where
  map = Substitute.mapDefault

instance Substitute.Functor Expression where
  map category = \case
    Variable {variable, instanciation = parameters Instanciation.::<> strategy}
      | parameters <- Substitute.map category <$> parameters,
        strategy <- Substitute.map category strategy,
        Strict.Just term <- Substitute.lookupTerm category variable ->
          let instanciation = case strategy of
                Mono {levity = Type.Constructor Type2.Strict} -> Strict.Vector.empty
                Mono {levity = Type.Constructor Type2.Lazy} -> Strict.Vector.empty
                Instanciation instanciation -> instanciation
                _ -> error "instanciation not known during substition"
              category =
                Substitute.SubstituteLocal
                  Shift.Id
                  (Substitute.Types parameters)
                  (Substitute.Evidences instanciation)
           in Substitute.map category term
    Variable {variable, instanciation} ->
      Variable
        { variable = Shift.map (Substitute.general category) variable,
          instanciation = Substitute.map category instanciation
        }
    Selector {selector, argument, instanciation} ->
      Selector
        { selector = Shift.map (Substitute.general category) selector,
          argument = Substitute.map category argument,
          instanciation = Substitute.map category instanciation
        }
    Constructor {constructor, arguments} ->
      Constructor
        { constructor = Shift.map (Substitute.general category) constructor,
          arguments = Substitute.map category <$> arguments
        }
    Method {method, evidence, instanciation, constraintCount} ->
      Method
        { method = Shift.map (Substitute.general category) method,
          evidence = Substitute.map category evidence,
          instanciation = Substitute.map category instanciation,
          constraintCount
        }
    Integer {integer} ->
      Integer
        { integer
        }
    Character {character} ->
      Character
        { character
        }
    Let {declarations, letBody} ->
      Let
        { declarations = Substitute.map (Substitute.Over category) declarations,
          letBody = Substitute.map (Substitute.Over category) letBody
        }
    Lambda {body} ->
      Lambda
        { body = Substitute.map (Substitute.Over category) body
        }
    Call {function, argument} ->
      Call
        { function = Substitute.map category function,
          argument = Substitute.map category argument
        }
    Join {statements} ->
      Join
        { statements = Substitute.map category statements
        }
    Wrap {newtypex, wrapped} ->
      Wrap
        { newtypex = Shift.map (Substitute.general category) newtypex,
          wrapped = Substitute.map category wrapped
        }
    Unwrap {newtypex, expression, instanciation} ->
      Unwrap
        { newtypex = Shift.map (Substitute.general category) newtypex,
          expression = Substitute.map category expression,
          instanciation = Substitute.map category instanciation
        }

monoVariable :: Type scope -> Term.Index scope -> Expression scope
monoVariable levity variable =
  Variable
    { variable,
      instanciation = Strict.Vector.empty Instanciation.::<> Instanciation.Mono {levity}
    }

bindingVariable :: Type scope -> Expression (Scope.SimpleDeclaration ':+ scope)
bindingVariable levity = monoVariable (shift levity) $ Term.SimpleDeclaration

lambdaVariable :: Expression (Scope.SimpleDeclaration ':+ scopes)
lambdaVariable = bindingVariable Type.lazy

patternVariable :: Type scope -> Expression (Scope.Pattern ':+ scope)
patternVariable levity = monoVariable (shift levity) $ Term.Pattern Term.At

patternVariableAt :: Type scope -> Int -> Expression (Scope.SimplePattern ':+ scope)
patternVariableAt levity index = monoVariable (shift levity) $ Term.SimplePattern index

character_ :: Char -> Expression scope
character_ character = Character {character}

join_ :: Statements scope -> Expression scope
join_ statements = Join {statements}

unwrap :: Type2.Index scope -> Expression scope -> Expression scope
unwrap newtypex expression =
  Unwrap
    { newtypex,
      expression,
      instanciation = Instanciation.monoStrict
    }

nil :: Expression scope
nil =
  Constructor
    { constructor = Constructor.nil,
      arguments = Strict.Vector.empty
    }

cons :: Expression scope -> Expression scope -> Expression scope
cons head tail =
  Constructor
    { constructor = Constructor.cons,
      arguments =
        Strict.Vector.fromList
          [ TypeLambda.monoLazy head,
            TypeLambda.monoLazy tail
          ]
    }

singleton :: Expression scope -> Expression scope
singleton element = cons element nil

eqChar :: Expression scope -> Expression scope -> Expression scope
eqChar =
  eq
    Evidence.Variable
      { variable = Index.Evidence.Direct Type2.Eq Type2.Char,
        instanciation = Instanciation.monoLazy
      }

eq :: Evidence scope -> Expression scope -> Expression scope -> Expression scope
eq evidence left right =
  Method
    { method = Method.equal,
      evidence,
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Eq.definition
    }
    `call` left
    `call` right

lessThenEqual :: Evidence scope -> Expression scope -> Expression scope -> Expression scope
lessThenEqual evidence left right =
  Method
    { method = Method.lessThenEqual,
      evidence,
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Ord.definition
    }
    `call` left
    `call` right

lessThenEqualInt :: Expression scope -> Expression scope -> Expression scope
lessThenEqualInt =
  lessThenEqual
    Evidence.Variable
      { variable = Index.Evidence.Direct Type2.Ord Type2.Int,
        instanciation = Instanciation.monoLazy
      }

compare :: Evidence scope -> Expression scope -> Expression scope -> Expression scope
compare evidence left right =
  Method
    { method = Method.compare,
      evidence,
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Ord.definition
    }
    `call` left
    `call` right

compareInt :: Expression scope -> Expression scope -> Expression scope
compareInt =
  compare
    Evidence.Variable
      { variable = Index.Evidence.Direct Type2.Ord Type2.Int,
        instanciation = Instanciation.monoLazy
      }

orderingEqual :: Expression scope
orderingEqual =
  Constructor
    { constructor = Constructor.eq,
      arguments = Strict.Vector.empty
    }

orderingCombine :: Expression scope -> Expression scope -> Expression scope
orderingCombine left right =
  Method
    { method = Method.combine,
      evidence =
        Evidence.Variable
          { variable = Index.Evidence.Direct Type2.Semigroup Type2.Ordering,
            instanciation = Instanciation.monoLazy
          },
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Semigroup.definition
    }
    `call` left
    `call` right

minBound, maxBound :: Evidence scope -> Expression scope
minBound evidence =
  Method
    { method = Method.minBound,
      evidence,
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Eq.definition
    }
maxBound evidence =
  Method
    { method = Method.maxBound,
      evidence,
      instanciation = Instanciation.monoLazy,
      constraintCount = Class.info Eq.definition
    }

purex :: Evidence scope -> Type scope -> Expression scope -> Expression scope
purex evidence pureType value =
  Method
    { method = Method.pure,
      evidence,
      instanciation = Instanciation.monoLazyWith [pureType],
      constraintCount = Class.info Applicative.definition
    }
    `call` value

run ::
  Evidence scope ->
  Type scope ->
  Type scope ->
  Expression scope ->
  Expression scope ->
  Expression scope
run evidence ignoreType thenType ignore thenx =
  Method
    { method = Method.thenx,
      evidence,
      instanciation = Instanciation.monoLazyWith [ignoreType, thenType],
      constraintCount = Class.info Monad.definition
    }
    `call` ignore
    `call` thenx

bind ::
  Evidence scope ->
  Type scope ->
  Type scope ->
  Expression scope ->
  Expression scope ->
  Expression scope
bind evidence argumentType afterType input output =
  Method
    { method = Method.bind,
      evidence,
      instanciation = Instanciation.monoLazyWith [argumentType, afterType],
      constraintCount = Class.info Monad.definition
    }
    `call` input
    `call` output

failx :: Evidence scope -> Type scope -> Expression scope
failx evidence abortType =
  Method
    { method = Method.fail,
      evidence,
      instanciation = Instanciation.monoLazyWith [abortType],
      constraintCount = Class.info MonadFail.definition
    }
    `call` nil

int :: Int -> Expression scope
int int =
  integer_
    (toInteger int)
    Evidence.Variable
      { variable = Index.Evidence.Direct Type2.Num Type2.Int,
        instanciation = Instanciation.monoLazy
      }

integer_ :: Integer -> Evidence scope -> Expression scope
integer_ integer evidence =
  Call
    { function =
        Method
          { method = Method.fromInteger,
            evidence,
            instanciation = Instanciation.monoLazy,
            constraintCount = Class.info Num.definition
          },
      argument = Integer {integer}
    }

float_ :: Rational -> Evidence scope -> Expression scope
float_ float evidence =
  Call
    { function =
        Method
          { method = Method.fromRational,
            evidence,
            instanciation = Instanciation.monoLazy,
            constraintCount = Class.info Fractional.definition
          },
      argument =
        Constructor
          { constructor = Constructor.makeRatio,
            arguments =
              Strict.Vector.fromList
                [ TypeLambda.monoStrict Integer {integer = numerator float},
                  TypeLambda.monoStrict Integer {integer = denominator float}
                ]
          }
    }

bool :: Bool -> Expression scope
bool value =
  Constructor
    { constructor = if value then Constructor.true else Constructor.false,
      arguments = Strict.Vector.empty
    }

true :: Expression scope
true = bool True

false :: Expression scope
false = bool False

infixr 3 &&

(&&) :: Expression scope -> Expression scope -> Expression scope
left && right = ifx left right false

infixr 2 ||

(||) :: Expression scope -> Expression scope -> Expression scope
left || right = ifx left true right

guard :: Statements scope -> Expression scope -> Expression scope
guard left done =
  Join
    Statements.Branch
      { left,
        right = Statements.Done {done}
      }

ifx :: Expression scope -> Expression scope -> Expression scope -> Expression scope
ifx condition thenx = guard (Statements.ifx condition thenx)

infixl 9 `call`

call :: Expression scope -> Expression scope -> Expression scope
call function argument = Call {function, argument}

class Simplify source where
  simplify :: source Normal Check scope -> Expression scope
  simplifyWith :: source Normal Check scope -> Strict.Vector (Expression scope) -> Expression scope
  simplifyWith main arguments = foldl Call (simplify main) arguments

instance Simplify Semantic.CallHead where
  simplify = \case
    Semantic.Variable {variable, instanciation = Solved instanciation} ->
      Variable
        { variable,
          instanciation
        }
    Semantic.Selector {selector, selectorInfo = Solved selectorInfo} ->
      Lambda
        { body = simplifySelector (shift selector) (shift selectorInfo) lambdaVariable
        }
    Semantic.Method
      { method,
        evidence = Solved evidence,
        instanciation = Solved instanciation,
        methodInfo = Solved MethodInfo {constraintCount}
      } ->
        Method
          { method,
            evidence,
            instanciation,
            constraintCount
          }
    Semantic.Constructor {constructor, constructorInfo = Solved constructorInfo} ->
      simplifyConstructor constructor constructorInfo 0 Reverse.Nil
  simplifyWith callHead arguments = case callHead of
    Semantic.Constructor {constructor, constructorInfo = Solved constructorInfo}
      | Semantic.ConstructorInfo.entryCount constructorInfo == length arguments ->
          simplifyConstructorExact constructor constructorInfo arguments
      | otherwise ->
          simplifyConstructor
            constructor
            constructorInfo
            (length arguments)
            (Reverse.fromList $ toList arguments)
    Semantic.Selector {selector, selectorInfo = Solved selectorInfo}
      | (argument : arguments) <- toList arguments ->
          foldl Call (simplifySelector selector selectorInfo argument) arguments
    _ -> foldl Call (simplify callHead) arguments

instance Simplify Semantic.Definition where
  simplify = Definition.desugar . Definition.simplify

instance Simplify Semantic.RightHandSide where
  simplify rightHandSide =
    Join
      { statements =
          RightHandSide.desugar $ RightHandSide.simplify rightHandSide
      }

type Proxy :: Semantic.Syntax -> Data.Kind.Type
data Proxy syntax = Proxy

class Monadic syntax where
  simplifyRun ::
    Semantic.Evidence syntax scope ->
    Expression scope ->
    Expression scope ->
    Expression scope
  simplifyBind ::
    Semantic.Evidence syntax scope ->
    Bool ->
    Expression scope ->
    Semantic.Pattern () Check scope ->
    Expression (Scope.Pattern ':+ scope) ->
    Expression scope
  simplifyPure :: Proxy syntax -> Expression scope -> Expression scope

instance Monadic 'Semantic.Statements.Do where
  simplifyRun (Semantic.Statements.Monad evidence effectType afterType) =
    run evidence effectType afterType
  simplifyBind
    (Semantic.Statements.Monad evidence effectType afterType)
    fail
    action
    patternx
    result =
      let check = Statements.bind (shift patternx) lambdaVariable done
            where
              done = Statements.Done {done = (Shift.map (Shift.Over Shift) result)}
          abort = Statements.Done {done = failx (shift evidence) (shift afterType)}
          statements
            | fail = Statements.Branch check abort
            | otherwise = check
          lambda = Lambda {body = Join {statements}}
          monadEvidence
            | fail = Evidence.Super {base = evidence, index = 0}
            | otherwise = evidence
       in bind monadEvidence effectType afterType action lambda
  simplifyPure _ = id

instance Monadic 'Semantic.Statements.Comprehension where
  simplifyRun Semantic.Statements.List {} check thenx = ifx check thenx nil
  simplifyBind
    (Semantic.Statements.List effectType afterType)
    fail
    action
    patternx
    result =
      let evidence = Evidence.Variable {variable, instanciation}
            where
              variable = Index.Evidence.Direct Type2.Monad Type2.List
              instanciation = Instanciation.monoLazy
          check = Statements.bind (shift patternx) lambdaVariable done
            where
              done = Statements.Done {done = (Shift.map (Shift.Over Shift) result)}
          abort = Statements.Done {done = nil}
          statements
            | fail = Statements.Branch check abort
            | otherwise = check
          lambda = Lambda {body = Join {statements}}
       in bind evidence effectType afterType action lambda
  simplifyPure _ = singleton

instance (Monadic syntax) => Simplify (Semantic.Statements syntax) where
  simplify = \case
    Semantic.Statements.Done {done} -> simplifyPure (Proxy :: Proxy syntax) (simplify done)
    Semantic.Statements.Let {declarations = Semantic.Declarations.Local declarations, body} ->
      Let
        { declarations = Declarations.simplify declarations,
          letBody = simplify body
        }
    Semantic.Statements.Run {evidence = Solved evidence, effect, after} ->
      simplifyRun evidence (simplify effect) (simplify after)
    Semantic.Statements.Bind {patternx, evidence = Solved evidence, fail, effect, thenx} ->
      simplifyBind evidence fail (simplify effect) (anonymize patternx) (simplify thenx)

simplifyConstructor ::
  Constructor.Index scope ->
  Semantic.ConstructorInfo scope ->
  Int ->
  List (Expression scope) ->
  Expression scope
simplifyConstructor constructor info argumentCount arguments
  | Semantic.ConstructorInfo.entryCount info > argumentCount =
      Lambda
        { body =
            simplifyConstructor
              (shift constructor)
              (shift info)
              (argumentCount + 1)
              (fmap shift arguments :> lambdaVariable)
        }
simplifyConstructor constructor info argumentCount arguments
  | arguments <- Strict.Vector.fromListN argumentCount (toList arguments) =
      simplifyConstructorExact constructor info arguments

simplifyConstructorExact ::
  Constructor.Index scope ->
  Semantic.ConstructorInfo scope ->
  Strict.Vector (Expression scope) ->
  Expression scope
simplifyConstructorExact constructor Semantic.ConstructorInfo {entries} arguments =
  Constructor
    { constructor,
      arguments = Strict.Vector.zipWith argument entries arguments
    }
  where
    argument EntryInfo {levity} field = TypeLambda.mono levity field
simplifyConstructorExact (Constructor.Index typeIndex _) Semantic.ConstructorInfo.Newtype arguments =
  Wrap
    { newtypex = typeIndex,
      wrapped = TypeLambda.monoStrict $ Strict.Vector.head arguments
    }

simplifySelector ::
  Selector.Index scope ->
  Semantic.SelectorInfo scope ->
  Expression scope ->
  Expression scope
simplifySelector (Selector.Index typeIndex _) Semantic.Selector.Newtype argument =
  Unwrap
    { newtypex = typeIndex,
      expression = argument,
      instanciation = Instanciation.monoStrict
    }
simplifySelector selector Semantic.Uniform {levity} argument =
  Selector
    { selector,
      argument,
      instanciation = Strict.Vector.empty Instanciation.::<> Instanciation.Mono {levity}
    }
simplifySelector (Selector.Index typeIndex _) Semantic.Disjoint {select} argument =
  Join {statements = mconcat statements}
  where
    generate index select =
      Statements.Bind
        { constructor = Constructor.Index typeIndex index,
          entryCount = Semantic.entryCount select,
          check = argument,
          thenx = case select of
            Semantic.Select {specificLevity, selection} ->
              Statements.Done
                { done = monoVariable (shift specificLevity) $ Term.SimplePattern selection
                }
            Semantic.Bottom {} -> Statements.Bottom
        }
    statements = zipWith generate [0 ..] $ toList select

instance Simplify Semantic.Expression where
  simplify = \case
    Semantic.CallHead {callHead, arguments} ->
      simplifyWith callHead (fmap simplify arguments)
    Semantic.Call {function, argument} ->
      Call
        { function = simplify function,
          argument = simplify argument
        }
    Semantic.Record {constructor, constructorInfo = Solved constructorInfo, fields} ->
      simplifyConstructorExact constructor constructorInfo arguments
      where
        entryCount = Semantic.ConstructorInfo.entryCount constructorInfo
        arguments = Strict.Vector.generate entryCount $ \index' ->
          case [ field
               | Semantic.Field
                   { index,
                     field
                   } <-
                   toList fields,
                 index == index'
               ] of
            [] -> Join {statements = Statements.Bottom}
            fields -> simplify $ last fields
    Semantic.Update
      { base,
        updateType,
        updates,
        updateInfo = Solved updateInfo,
        permissive
      } -> case updateInfo of
        Semantic.Update.Newtype ->
          Wrap
            { newtypex = updateType,
              wrapped = case Strict.Vector.last updates of
                Semantic.Field {field} -> TypeLambda.monoStrict $ simplify field
            }
        Semantic.Updates {updates = updateInfo} ->
          Call
            { function =
                Lambda
                  { body =
                      Join
                        { statements = foldr1 (<>) $ Strict.Vector.imap update updateInfo
                        }
                  },
              argument = simplify base
            }
        where
          update constructorIndex Update {levities, selectorIndexes} =
            Statements.Bind
              { constructor,
                entryCount = length levities,
                check = lambdaVariable,
                thenx =
                  Statements.Done
                    { done =
                        if
                          | not permissive, any illegal updates -> Join {statements = Statements.Bottom}
                          | otherwise ->
                              Constructor
                                { constructor = shift constructor,
                                  arguments = Strict.Vector.imap generate selectorIndexes
                                }
                    }
              }
            where
              illegal Semantic.Field {index} = Strict.Just index `notElem` selectorIndexes
              generate index selectorIndex =
                case [ shift $ shift $ simplify field
                     | Semantic.Field {index, field} <- toList updates,
                       selectorIndex == Strict.Just index
                     ] of
                  [] -> TypeLambda.mono levity $ monoVariable levity (Term.SimplePattern index)
                  expressions -> TypeLambda.mono levity $ last expressions
                where
                  levity = shift $ shift $ levities Strict.Vector.! index
              constructor =
                Constructor.Index
                  { typeIndex = shift updateType,
                    constructorIndex
                  }
    Semantic.Integer {integer, evidence = Solved evidence} -> integer_ integer evidence
    Semantic.Float {float, evidence = Solved evidence} -> float_ float evidence
    Semantic.Tuple {elements} ->
      Constructor
        { constructor = Constructor.tuple (length elements),
          arguments = Strict.Vector.map argument elements
        }
      where
        argument element = TypeLambda.monoLazy (simplify element)
    Semantic.List {items} ->
      foldr (cons . simplify) nil items
    Semantic.Comprehension {statements} -> simplify statements
    Semantic.Let {declarations = Semantic.Declarations.Local declarations, letBody} ->
      Let
        { declarations = Declarations.simplify declarations,
          letBody = simplify letBody
        }
    Semantic.If {condition, thenx, elsex} ->
      ifx (simplify condition) (simplify thenx) (simplify elsex)
    Semantic.Case {scrutinee, cases}
      | null cases ->
          Join
            { statements = Statements.Bottom
            }
      | otherwise ->
          Call
            { function =
                Definition.desugar $
                  foldr1 (<>) (Definition . Function.simplify <$> toList cases),
              argument = simplify scrutinee
            }
    Semantic.LambdaCase {cases}
      | null cases ->
          Lambda
            { body =
                Join
                  { statements = Statements.Bottom
                  }
            }
      | otherwise ->
          Definition.desugar $
            foldr1 (<>) (Definition . Function.simplify <$> toList cases)
    Semantic.Lambda {parameter, body} ->
      let definition =
            Bound
              { patternx = Pattern.anonymize parameter,
                body = Function.simplify body
              }
       in Definition.desugar Definition {definition}
    Semantic.MultiwayIf {branches} ->
      Join {statements = foldl1 Statements.Branch (Statements.simplify <$> branches)}
    Semantic.Character {character} ->
      Character {character}
    Semantic.String {string} ->
      foldr (cons . Character) nil (StringLiteral.unpack string)
    Semantic.Do {dox} -> simplify dox
    Semantic.Annotation {expression = Known expression, annotation, instanciation = Solved instanciation} ->
      Let
        { declarations = Declarations.single $ shift $ Declaration.annotation expression annotation,
          letBody =
            Variable
              { variable = Term.Declaration 0,
                instanciation = shift instanciation
              }
        }
    Semantic.RightSection {left, right} -> do
      Lambda
        { body =
            Call
              { function =
                  Call
                    { function = shift $ simplify left,
                      argument = lambdaVariable
                    },
                argument = shift $ simplify right
              }
        }
    Semantic.Negate {evidence = Solved evidence, negative} ->
      Call
        { function =
            Method
              { method = Method.negate,
                evidence,
                instanciation = Instanciation.monoLazy,
                constraintCount = Class.info Num.definition
              },
          argument = simplify negative
        }
    where
      cons head tail =
        Constructor
          { constructor = Constructor.cons,
            arguments =
              Strict.Vector.fromList
                [ TypeLambda.monoLazy head,
                  TypeLambda.monoLazy tail
                ]
          }
      nil =
        Constructor
          { constructor = Constructor.nil,
            arguments = Strict.Vector.empty
          }
