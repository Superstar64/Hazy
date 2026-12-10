module Core.Tree.Statements where

import Core.Substitute (Category (SubstituteLet))
import qualified Core.Substitute as Substitute
import {-# SOURCE #-} Core.Tree.Declarations (Declarations)
import {-# SOURCE #-} qualified Core.Tree.Declarations as Declarations
import {-# SOURCE #-} Core.Tree.Expression (Expression)
import {-# SOURCE #-} qualified Core.Tree.Expression as Expression
import {-# SOURCE #-} qualified Core.Tree.Expression1 as Expression1
import Core.Tree.Forall (ForallOver (..))
import qualified Core.Tree.Forall as Forall
import Core.Tree.Instanciation (Instanciation)
import qualified Core.Tree.Instanciation as Instanciation
import qualified Core.Tree.Type as Type
import Core.Tree.TypeLambda (TypeLambda, TypeLambdaOver (..))
import qualified Core.Tree.TypeLambda as TypeLambda
import Data.Foldable (toList)
import qualified Data.Map as Map
import Data.Strict.Vector1 as Strict.Vector1 (fromList', uncons)
import Data.Vector.Strict ((//))
import qualified Data.Vector.Strict as Strict.Vector
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Constructor as Constructor2
import qualified Semantic.Index.Term as Term
import Semantic.Layout (Normal)
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import Semantic.Shift0 (shift)
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.Body as Semantic (Body (..))
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import qualified Semantic.Tree.Declarations as Semantic.Declarations
import qualified Semantic.Tree.Info.Constructor as Semantic (ConstructorInfo (..))
import qualified Semantic.Tree.Info.Constructor as Semantic.ConstructorInfo
import Semantic.Tree.Pattern (Bounded (..), Failable (Unused), Pattern (..))
import qualified Semantic.Tree.Pattern as Pattern
import qualified Semantic.Tree.Statements as Semantic (Guard, Statements (..))
import qualified Syntax.StringLiteral as StringLiteral
import Prelude hiding (Bounded)

data Statements scope
  = Done {done :: !(Expression scope)}
  | Bind
      { constructor :: !(Constructor.Index scope),
        entryCount :: !Int,
        check :: !(Expression scope),
        thenx :: !(Statements (Scope.SimplePattern ':+ scope))
      }
  | Let
      { declarations :: !(Declarations (Scope.Declaration ':+ scope)),
        letBody :: !(Statements (Scope.Declaration ':+ scope))
      }
  | LetOne
      { declaration :: !(TypeLambda scope),
        body :: !(Statements (Scope.SimpleDeclaration ':+ scope))
      }
  | Branch
      { left :: !(Statements scope),
        right :: !(Statements scope)
      }
  | Bottom
  deriving (Show)

instance Semigroup (Statements scope) where
  (<>) = Branch

instance Monoid (Statements scope) where
  mempty = Bottom

instance Shift0.Functor Statements where
  map = Shift.mapDefault

instance Shift.Functor Statements where
  map = Substitute.mapDefault

instance Substitute.Functor Statements where
  map category = \case
    Done {done} ->
      Done
        { done = Substitute.map category done
        }
    Bind {constructor, entryCount, check, thenx} ->
      Bind
        { constructor = Shift.map (Substitute.general category) constructor,
          entryCount,
          check = Substitute.map category check,
          thenx = Substitute.map (Substitute.Over category) thenx
        }
    LetOne {declaration, body} ->
      LetOne
        { declaration = Substitute.map category declaration,
          body = Substitute.map (Substitute.Over category) body
        }
    Let {declarations, letBody} ->
      Let
        { declarations = Substitute.map (Substitute.Over category) declarations,
          letBody = Substitute.map (Substitute.Over category) letBody
        }
    Branch {left, right} ->
      Branch
        { left = Substitute.map category left,
          right = Substitute.map category right
        }
    Bottom -> Bottom

letBind :: Pattern () Check scope -> TypeLambda scope -> Statements (Scope.Pattern ':+ scope) -> Statements scope
letBind patternx check thenx =
  LetOne
    { declaration = check,
      body = bind (shift patternx) Term.SimpleDeclaration (Shift.map (Shift.Over Shift.Shift) thenx)
    }

bind :: Pattern () Check scope -> Term.Index scope -> Statements (Scope.Pattern ':+ scope) -> Statements scope
bind Pattern.Wildcard {} check thenx =
  Shift.map (Shift.Rename check Shift.:. Shift.ReplaceWildcard) thenx
bind patternx@Pattern.Match {match, irrefutable} check thenx
  | irrefutable =
      Shift.map (Shift.Rename check) $
        replace
          (Pattern.children False $ shift match)
          (shift patternx {irrefutable = False})
          (shift check)
          (Shift.map Shift.LetPattern thenx)
bind Pattern.Match {typex, match, instanciation} check thenx =
  case match of
    Pattern.Constructor {constructor, patterns, constructorInfo = Solved constructorInfo} ->
      go (length patterns - 1)
      where
        -- todo this is `O(n^2)`
        go (-1)
          | Solved instanciation <- instanciation =
              finalize constructor constructorInfo check instanciation thenx
        go index = case patterns Strict.Vector.! index of
          Pattern.Wildcard {} -> go (index - 1)
          target@Pattern.Match {typex = Solved innerType}
            | patterns <-
                patterns
                  // [ ( index,
                         Pattern.Wildcard
                           { startPosition = (),
                             typex = Solved innerType,
                             names = Map.empty
                           }
                       )
                     ],
              match <-
                Pattern.Constructor
                  { constructorPosition = (),
                    constructor,
                    patterns,
                    constructorInfo = Solved constructorInfo,
                    failable = Unused
                  },
              patternx <-
                Pattern.Match
                  { startPosition = (),
                    typex,
                    names = Map.empty,
                    instanciation,
                    match,
                    irrefutable = False
                  },
              target <- shift target,
              variable <- Term.Pattern $ Term.Select index Term.At,
              thenx <- Shift.map (Shift.SimplifyPattern index) thenx ->
                bind patternx check (bind target variable thenx)
    Pattern.Record {constructor, fields, constructorInfo = Solved constructorInfo} ->
      go (length fields - 1)
      where
        go (-1)
          | indexes <- (\Pattern.Field {index} -> index) <$> fields,
            thenx <- Shift.map (Shift.RenamePattern (indexes Strict.Vector.!)) thenx,
            Solved instanciation <- instanciation =
              finalize constructor constructorInfo check instanciation thenx
        go index = case fields Strict.Vector.! index of
          Pattern.Field {index = field, field = patternx} -> case patternx of
            Pattern.Wildcard {} -> go (index - 1)
            target@Pattern.Match {typex = Solved innerType}
              | fields <-
                  fields
                    // [ ( index,
                           Pattern.Field
                             { index = field,
                               field =
                                 Pattern.Wildcard
                                   { startPosition = (),
                                     typex = Solved innerType,
                                     names = Map.empty
                                   }
                             }
                         )
                       ],
                match <-
                  Pattern.Record
                    { constructorPosition = (),
                      constructor,
                      fields,
                      constructorInfo = Solved constructorInfo,
                      failable = Unused
                    },
                patternx <-
                  Pattern.Match
                    { startPosition = (),
                      typex,
                      match,
                      instanciation,
                      irrefutable = False,
                      names = Map.empty
                    },
                target <- shift target,
                variable <- Term.Pattern $ Term.Select index Term.At,
                thenx <- Shift.map (Shift.SimplifyPattern index) thenx ->
                  bind patternx check (bind target variable thenx)
    Pattern.List {items}
      | (head, items) <- Strict.Vector1.uncons items,
        match <- case Strict.Vector.uncons items of
          -- todo this is inefficent
          Just (head, tail) ->
            Pattern.List
              { items = Strict.Vector1.fromList' head (toList tail)
              }
          Nothing ->
            Pattern.Constructor
              { constructorPosition = (),
                constructor = Constructor.nil,
                patterns = Strict.Vector.empty,
                constructorInfo = Solved Semantic.ConstructorInfo {levities = Strict.Vector.empty},
                failable = Unused
              },
        tail <-
          Pattern.Match
            { startPosition = (),
              typex,
              match,
              instanciation = Solved Instanciation.monoLazy,
              irrefutable = False,
              names = Map.empty
            },
        patterns <- Strict.Vector.fromList [head, tail],
        match <-
          Pattern.Constructor
            { constructorPosition = (),
              constructor = Constructor.cons,
              patterns,
              constructorInfo =
                Solved
                  Semantic.ConstructorInfo
                    { levities = Strict.Vector.fromList [Type.lazy, Type.lazy]
                    },
              failable = Unused
            },
        cons <-
          Pattern.Match
            { startPosition = (),
              typex,
              match,
              instanciation,
              irrefutable = False,
              names = Map.empty
            } ->
          bind cons check (Shift.map Shift.SimplifyList thenx)
    Pattern.String {string}
      | let wrap character
              | match <- Pattern.Character {character} =
                  Pattern.Match
                    { startPosition = (),
                      typex = Solved $ Forall.mono Type.lazy Type.char,
                      match,
                      instanciation = Solved Instanciation.monoLazy,
                      irrefutable = False,
                      names = Map.empty
                    },
        characters <- map wrap $ StringLiteral.unpack string,
        match <- case characters of
          (head : tail) ->
            Pattern.List
              { items = Strict.Vector1.fromList' head tail
              }
          [] ->
            Pattern.Constructor
              { constructorPosition = (),
                constructor = Constructor.nil,
                patterns = Strict.Vector.empty,
                constructorInfo = Solved Semantic.ConstructorInfo {levities = Strict.Vector.empty},
                failable = Unused
              },
        patternx <-
          Pattern.Match
            { startPosition = (),
              typex,
              match,
              instanciation,
              irrefutable = False,
              names = Map.empty
            } ->
          bind patternx check thenx
    Pattern.Character {character}
      | Solved instanciation <- instanciation ->
          bind
            Pattern.Wildcard
              { startPosition = (),
                typex,
                names = Map.empty
              }
            check
            Bind
              { constructor = Constructor.true,
                entryCount = 0,
                check =
                  Expression.eqChar
                    (Expression1.patternVariable instanciation)
                    (Expression.character_ character),
                thenx = shift thenx
              }
    Pattern.Integer {integer, evidence = Solved evidence, equal = Solved equal}
      | Solved instanciation <- instanciation ->
          bind
            Pattern.Wildcard
              { startPosition = (),
                typex,
                names = Map.empty
              }
            check
            Bind
              { constructor = Constructor.true,
                entryCount = 0,
                check =
                  Expression.eq
                    (shift equal)
                    (Expression1.patternVariable $ instanciation)
                    (Expression.integer_ integer $ shift evidence),
                thenx = shift thenx
              }
    Pattern.Float {float, evidence = Solved evidence, equal = Solved equal}
      | Solved instanciation <- instanciation ->
          bind
            Pattern.Wildcard
              { startPosition = (),
                typex,
                names = Map.empty
              }
            check
            Bind
              { constructor = Constructor.true,
                entryCount = 0,
                check =
                  Expression.eq
                    (shift equal)
                    (Expression1.patternVariable instanciation)
                    (Expression.float_ float $ shift evidence),
                thenx = shift thenx
              }

replace ::
  [Bounded scope] ->
  Pattern () Check scope ->
  Term.Index scope ->
  Statements (Scope.Pattern ':+ scope) ->
  Statements scope
replace bounded patternx check thenx = case bounded of
  [] -> Shift.map (Shift.Unshift $ error "bad irrefutable replace") thenx
  Bounded bound lazy typex : bounded ->
    LetOne
      { declaration =
          let typex'@ForallOver {parameters, constraints} = Forall.reinstanciate typex
              done = Expression1.variable_ (Term.Pattern bound) (shift $ Instanciation.expand realType)
                where
                  realType = if lazy then typex' else typex
           in TypeLambdaOver
                { parameters,
                  constraints,
                  result = Expression.join_ $ bind (shift patternx) (shift check) Done {done}
                },
        body =
          replace
            (shift <$> bounded)
            (shift patternx)
            (shift check)
            (Shift.map (Shift.ReplaceIrrefutable bound) thenx)
      }

finalize ::
  Constructor.Index scope ->
  Semantic.ConstructorInfo scope ->
  Term.Index scope ->
  Instanciation scope ->
  Statements (Scope.Pattern ':+ scope) ->
  Statements scope
finalize constructor constructorInfo check instanciation thenx =
  Shift.map (Shift.Rename check) $
    finish
      (shift constructor)
      (shift constructorInfo)
      (shift check)
      (shift instanciation)
      (Shift.map Shift.LetPattern thenx)

finish ::
  Constructor.Index scope ->
  Semantic.ConstructorInfo scope ->
  Term.Index scope ->
  Instanciation scope ->
  Statements (Scope.Pattern ':+ scope) ->
  Statements scope
finish constructor constructorInfo check instanciation thenx =
  case constructorInfo of
    Semantic.Newtype -> Substitute.map category $ Shift.map precategory thenx
      where
        precategory = Shift.FinishNewtype Shift.:. Shift.FinishPattern
        replacement = shift $ Expression.unwrap newtypex $ Expression1.variable_ check instanciation
          where
            Constructor.Index newtypex _ = constructor
        category = SubstituteLet Shift.Id replacement
    Semantic.ConstructorInfo {levities} ->
      Bind
        { constructor,
          entryCount = length levities,
          check = Expression1.variable_ check instanciation,
          thenx = Shift.map Shift.FinishPattern thenx
        }

true :: Pattern () Check scope
true =
  ( Pattern.Match
      { startPosition = (),
        typex = Solved $ Forall.mono Type.lazy Type.bool,
        names = Map.empty,
        instanciation = Solved Instanciation.monoStrict,
        match =
          Pattern.Constructor
            { constructorPosition = (),
              constructor = Constructor2.true,
              patterns = Strict.Vector.empty,
              constructorInfo = Solved Semantic.ConstructorInfo {levities = Strict.Vector.empty},
              failable = Unused
            },
        irrefutable = False
      }
  )

ifx :: Expression scope -> Expression scope -> Statements scope
ifx condition thenx = letBind true (TypeLambda.monoStrict condition) Done {done = shift thenx}

class Simplify statements where
  simplify :: statements Normal Check scope -> Statements scope

instance (guard ~ Semantic.Guard) => Simplify (Semantic.Statements guard) where
  simplify = \case
    Semantic.Done {done} -> Done {done = Expression.simplify done}
    Semantic.Run {effect, after} ->
      letBind
        true
        (TypeLambda.monoStrict $ Expression.simplify effect)
        (shift $ simplify after)
    Semantic.Bind {patternx, effect, thenx} ->
      letBind
        (Pattern.anonymize patternx)
        (TypeLambda.monoLazy $ Expression.simplify effect)
        (simplify thenx)
    Semantic.Let {declarations = Semantic.Declarations.Local declarations, body} ->
      Let
        { declarations = Declarations.simplify declarations,
          letBody = simplify body
        }

instance Simplify Semantic.Body where
  simplify = \case
    Semantic.Body {body} ->
      Done {done = Expression.simplify body}
    Semantic.Guards {guards} ->
      foldr1 Branch (simplify <$> guards)

call :: Statements scope -> Expression scope -> Statements scope
call statements argument = case statements of
  Done {done} -> Done {done = Expression.call done argument}
  Bind {constructor, entryCount, check, thenx} ->
    Bind
      { constructor,
        entryCount,
        check,
        thenx = call thenx (shift argument)
      }
  Let {declarations, letBody} ->
    Let
      { declarations,
        letBody = call letBody (shift argument)
      }
  LetOne {declaration, body} ->
    LetOne
      { declaration,
        body = call body (shift argument)
      }
  Branch {left, right} ->
    Branch
      { left = call left argument,
        right = call right argument
      }
  Bottom -> Bottom
