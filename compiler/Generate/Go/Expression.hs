module Generate.Go.Expression where

import Control.Monad.ST (ST)
import Core.Tree.Constraints (ConstraintsF (Constraints, Value))
import qualified Core.Tree.Constraints
import Core.Tree.Expression (Expression (..))
import Core.Tree.Instanciation (Instanciation, InstanciationF (..), StrategyF (..))
import qualified Core.Tree.Type as Type
import Core.Tree.TypeLambda (TypeLambda, TypeLambdaOver (..))
import Data.Char (ord)
import Data.Foldable (toList)
import qualified Data.Vector as Vector
import qualified Data.Vector.Strict as Strict
import qualified Generate.Binding.Term as Term
import Generate.Context (Context (..), fresh, singleBinding, symbol, (!-))
import qualified Generate.Context as Context
import {-# SOURCE #-} qualified Generate.Go.Declarations as Declarations
import qualified Generate.Go.Evidence as Evidence
import qualified Generate.Go.Statements as Statements
import qualified Generate.Info as Info
import qualified Generate.Mangle as Mangle
import Generate.Target (Target (..), finish)
import qualified Javascript.Tree.Expression as Javascript (Expression (..))
import qualified Javascript.Tree.Field as Javascript (Field (..))
import qualified Javascript.Tree.Statement as Javascript (Statement (..))
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Method as Method
import qualified Semantic.Index.Selector as Selector
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (SimpleDeclaration)
import qualified Semantic.Scope as Scope

delay :: [Javascript.Statement 'True] -> Javascript.Expression
delay body =
  let flag =
        Javascript.Expression
          Javascript.Assign
            { target =
                Javascript.Member
                  { object = Javascript.This,
                    field = Mangle.lazy
                  },
              value =
                Javascript.Number
                  { number = 0
                  }
            }
      return =
        Javascript.Return
          Javascript.Member
            { object = Javascript.This,
              field = Mangle.value
            }
      fields =
        [ ( Mangle.lazy,
            Javascript.Literal
              { literal = Javascript.Number {number = 1}
              }
          ),
          ( Mangle.value,
            Javascript.Method
              { definition = mconcat [body, [flag], [return]]
              }
          )
        ]
   in Javascript.Object {fields}

strict :: Javascript.Expression -> Javascript.Expression
strict literal =
  let fields =
        [ ( Mangle.lazy,
            Javascript.Literal
              { literal = Javascript.Number {number = 0}
              }
          ),
          ( Mangle.value,
            Javascript.Literal
              { literal
              }
          )
        ]
   in Javascript.Object {fields}

done :: Javascript.Expression
done =
  Javascript.Member
    { object = Javascript.This,
      field = Mangle.value
    }

force :: Javascript.Expression -> Javascript.Expression
force object =
  let base =
        Javascript.Member
          { object,
            field = Mangle.value
          }
      value =
        Javascript.Ternary
          { condition =
              Javascript.Member
                { object,
                  field = Mangle.lazy
                },
            valid =
              Javascript.Call
                { function = base,
                  arguments = []
                },
            invalid = base
          }
   in value

implicit :: Context s scope -> Javascript.Expression -> Instanciation scope -> ST s Javascript.Expression
implicit _ thunk@value (_ ::<> Mono {levity}) =
  pure $
    if Info.strict levity
      then
        value
      else
        force thunk
implicit context function (_ ::<> Instanciation arguments) = do
  arguments <- traverse (Evidence.generate context) (toList arguments)
  pure Javascript.Call {function, arguments}

generateConstructor ::
  Context s scope ->
  Constructor.Index scope ->
  Strict.Vector (TypeLambda scope) ->
  ST s ([Javascript.Statement 'True], Javascript.Expression)
generateConstructor context Constructor.Index {constructorIndex} arguments = do
  (extra, arguments) <- unzip <$> traverse (fullDeclaration context Done) (toList arguments)
  let tag = Javascript.Number constructorIndex
      elements = map Javascript.Literal (tag : arguments)
      fields = zip Mangle.fields elements
      object = Javascript.Object {fields}
  pure (concat extra, object)

generateLambda :: Context s scope -> Expression (SimpleDeclaration 'Scope.:+ scope) -> ST s Javascript.Expression
generateLambda context body = do
  name <- fresh context
  context <- pure $ singleBinding name context
  statements <- generateInto context Return body
  pure
    Javascript.Arrow
      { parameters = [name],
        body = statements
      }

generateCharacter :: Char -> Javascript.Expression
generateCharacter character = Javascript.Number {number = ord character}

generateInteger :: Integer -> Javascript.Expression
generateInteger integer = Javascript.BigInt {bigInt = integer}

strictLevity = \case
  Type.Constructor Type2.Strict -> True
  _ -> False

strictInstanciation = \case
  _ ::<> Mono {levity} -> strictLevity levity
  _ -> False

strictConstraints = \case
  Value {levity} -> strictLevity levity
  _ -> False

noConstraints = Context.evidenceBindings Vector.empty

-- |
-- Is the thunk a part of a binding group or not?
data Binder
  = Done
  | Group

thunk :: Context s scope -> Binder -> Expression scope -> ST s Javascript.Expression
thunk context Done Variable {variable, instanciation = _ ::<> Mono {levity}}
  | Term.Binding name <- context !- variable = do
      name <- symbol context name
      if Info.strict levity
        then pure $ strict Javascript.Variable {name}
        else pure Javascript.Variable {name}
thunk context binder expression = case expression of
  Constructor {constructor, arguments} -> do
    (extra, value) <- generateConstructor context constructor arguments
    if not (null extra)
      then do
        let body = extra ++ [Javascript.Expression Javascript.Assign {target = done, value}]
        pure (delay body)
      else do
        pure (strict value)
  Character {character} -> pure (strict $ generateCharacter character)
  Integer {integer} -> pure (strict $ generateInteger integer)
  Lambda {body} -> do
    value <- generateLambda context body
    pure $ strict value
  Wrap {wrapped = TypeLambdaOver {constraints, result}}
    | strictConstraints constraints -> thunk (noConstraints context) binder result
  Unwrap {expression, instanciation}
    | strictInstanciation instanciation -> thunk context binder expression
  _ -> do
    body <- generateInto context (Assign done) expression
    pure (delay body)

generatePure,
  generateImpure ::
    Context s scope ->
    Expression scope ->
    ST s ([Javascript.Statement 'True], Javascript.Expression)
generateImpure context expression = case expression of
  Variable {variable, instanciation} -> do
    let Term.Binding name = context !- variable
    name <- symbol context name
    let expression = Javascript.Variable {name}
    result <- implicit context expression instanciation
    pure ([], result)
  Method
    { method = Method.Index {methodIndex},
      evidence,
      instanciation,
      constraintCount
    } -> do
      evidence <- Evidence.generate context evidence
      name <- Context.fresh context
      let value =
            Javascript.Member
              { object = evidence,
                field = Mangle.fields !! (methodIndex + constraintCount)
              }
          statement = Javascript.Const name value
          expression = Javascript.Variable {name}
      result <- implicit context expression instanciation
      pure ([statement], result)
  Selector
    { selector = Selector.Index {selectorIndex},
      argument,
      instanciation
    } -> do
      (statements, object) <- generateImpure context argument
      let select =
            Javascript.Member
              { object,
                field = Mangle.fields !! (selectorIndex + 1)
              }
      result <- implicit context select instanciation
      pure (statements, result)
  Call {function, argument} -> do
    (statements, function) <- generateImpure context function
    argument <- thunk context Done argument
    let call =
          Javascript.Call
            { function,
              arguments = [argument]
            }
    pure (statements, call)
  Let {declarations, letBody} -> do
    (context, declarations) <- Declarations.generate context declarations
    (extra, result) <- generateImpure context letBody
    pure (declarations ++ extra, result)
  Wrap {wrapped} -> fullDeclaration context Done wrapped
  Unwrap {expression, instanciation} -> do
    (declarations, expression) <- generatePure context expression
    expression <- implicit context expression instanciation
    pure $ (declarations, expression)
  _ -> generatePure context expression
generatePure context expression = case expression of
  Constructor {constructor, arguments} -> do
    generateConstructor context constructor arguments
  Character {character} -> pure ([], generateCharacter character)
  Integer {integer} -> pure ([], generateInteger integer)
  Lambda {body} -> do
    value <- generateLambda context body
    pure ([], value)
  Wrap {wrapped = TypeLambdaOver {constraints, result}}
    | strictConstraints constraints -> generatePure (noConstraints context) result
  Unwrap {expression, instanciation}
    | strictInstanciation instanciation -> generatePure context expression
  _ -> do
    name <- fresh context
    let letx = Javascript.Let name
    body <- generateInto context (Assign Javascript.Variable {name}) expression
    pure (letx : body, Javascript.Variable {name})

generateInto ::
  Context s scope ->
  Target return ->
  Expression scope ->
  ST s [Javascript.Statement 'True]
generateInto context target = \case
  Let {declarations, letBody} -> do
    (context, declarations) <- Declarations.generate context declarations
    result <- generateInto context target letBody
    pure $ declarations ++ result
  Join {statements} -> Statements.generate context target statements
  Wrap {wrapped = TypeLambdaOver {constraints, result}}
    | strictConstraints constraints -> generateInto (noConstraints context) target result
  Unwrap {expression, instanciation}
    | strictInstanciation instanciation -> generateInto context target expression
  expression -> do
    (extra, value) <- generateImpure context expression
    pure $ extra ++ [finish target value]

fullDeclaration ::
  Context s scope ->
  Binder ->
  TypeLambda scope ->
  ST s ([Javascript.Statement 'True], Javascript.Expression)
fullDeclaration context binder TypeLambdaOver {constraints, result = expression} = do
  let count = case constraints of
        Constraints constraints -> length constraints
        Value {} -> 0
  fresh <- Vector.replicateM count (Context.fresh context)
  context <- pure $ Context.evidenceBindings fresh context
  case constraints of
    Value {levity} ->
      if Info.strict levity
        then do
          generatePure context expression
        else do
          expression <- thunk context binder expression
          pure ([], expression)
    Constraints {} -> do
      statements <- generateInto context Return expression
      pure
        ( [],
          Javascript.Arrow
            { parameters = toList fresh,
              body = statements
            }
        )

declaration :: Context s scope -> TypeLambda scope -> ST s Javascript.Expression
declaration context lambda = do
  lambda <- fullDeclaration context Group lambda
  case lambda of
    ([], expression) -> pure expression
    _ -> error "bad declaration"
