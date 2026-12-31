-- | The Drasil Modelling Expression language
module Language.Drasil.ModelExpr.Lang (
  ModelExpr, ModelExprF(..), DerivType(..),
  SpaceBinOp(..), StatBinOp(..), AssocBoolOper(..)
) where

import Prelude hiding (sqrt)
import Data.Bitraversable (bitraverse)
import Data.Foldable (toList)
import qualified Data.Set as DSet
import Data.Traversable (fmapDefault, foldMapDefault)

import Control.Lens ((^.))

import Drasil.Database (HasUID(..), UID, HasChunkRefs(..))

import Language.Drasil.Expr.Lang
  (Completeness(..), ArithBinOp(..), EqBinOp(..), LABinOp(..), OrdBinOp(..),
   VVVBinOp(..), VVNBinOp(..), NVVBinOp(..), ESSBinOp(..), ESBBinOp(..), AssocArithOper(..),
   AssocConcatOper(..),
   UFunc(..), UFuncB(..), UFuncVV(..), UFuncVN(..))
import Language.Drasil.Expr.Class (ExprC(..), square)
import Language.Drasil.Expr.Literal (Literal(..))
import Language.Drasil.Expr.Literal.Class (LiteralC(..))
import Language.Drasil.Nugget.Domains (DomainDesc(..), RTopology(..))
import Language.Drasil.Nugget.Intervals (RealInterval)
import Language.Drasil.Nugget.Space (Space)

-- Binary functions

-- | Associative boolean operators (and, or).
data AssocBoolOper = And | Or | Equivalence
  deriving (Eq, Show)

-- | Statements involving 2 arguments.
data StatBinOp = Defines
  deriving Eq

-- | @Value -> Space -> Bool@ operators.
data SpaceBinOp = IsIn
  deriving Eq

-- | Determines the type of the derivative (either a partial derivative or a total derivative).
data DerivType = Part | Total
  deriving Eq

-- | Expression language where all terms are supposed to have a meaning, but
--   that meaning may not be that of a definite value. For example,
--   specification expressions, especially with quantifiers, belong here.
--   The parameter @a@ is the type of the identifiers the expression refers to.
data ModelExprF a where
  -- | Brings a literal into the expression language.
  Lit       :: Literal -> ModelExprF a

  -- | Introduce Space values into the expression language.
  Spc       :: Space -> ModelExprF a

  -- | Takes an associative arithmetic operator with a list of expressions.
  AssocA    :: AssocArithOper -> [ModelExprF a] -> ModelExprF a
  -- | Takes an associative boolean operator with a list of expressions.
  AssocB    :: AssocBoolOper  -> [ModelExprF a] -> ModelExprF a

  AssocC    :: AssocConcatOper -> [ModelExprF a] -> ModelExprF a
  -- | Derivative syntax is:
  --   Type ('Part'ial or 'Total') -> principal part of change -> with respect to
  --   For example: Deriv Part y x1 would be (dy/dx1).
  Deriv     :: Integer -> DerivType -> ModelExprF a -> a -> ModelExprF a
  -- | C stands for "Chunk", for referring to a chunk in an expression.
  --   Implicitly assumes that the chunk has a symbol.
  C         :: a -> ModelExprF a
  -- | Function applications.
  FCall     :: a -> [ModelExprF a] -> ModelExprF a
  -- | For multi-case expressions, each pair represents one case.
  Case      :: Completeness -> [(ModelExprF a, ModelExprF a)] -> ModelExprF a
  -- | Represents a matrix of expressions.
  Matrix    :: [[ModelExprF a]] -> ModelExprF a
  -- | Represents a set of expressions
  Set       :: Space -> [ModelExprF a] -> ModelExprF a
  -- | used to refernce the (name + type = variable )
  Variable  :: String -> ModelExprF a -> ModelExprF a
  -- | Unary operation for most functions (eg. sin, cos, log, etc.).
  UnaryOp       :: UFunc -> ModelExprF a -> ModelExprF a
  -- | Unary operation for @Bool -> Bool@ operations.
  UnaryOpB      :: UFuncB -> ModelExprF a -> ModelExprF a
  -- | Unary operation for @Vector -> Vector@ operations.
  UnaryOpVV     :: UFuncVV -> ModelExprF a -> ModelExprF a
  -- | Unary operation for @Vector -> Number@ operations.
  UnaryOpVN     :: UFuncVN -> ModelExprF a -> ModelExprF a

  -- | Binary operator for arithmetic between expressions (fractional, power, and subtraction).
  ArithBinaryOp :: ArithBinOp -> ModelExprF a -> ModelExprF a -> ModelExprF a
  -- | Binary operator for equality between expressions.
  EqBinaryOp    :: EqBinOp -> ModelExprF a -> ModelExprF a -> ModelExprF a
  -- | Binary operator for indexing two expressions.
  LABinaryOp    :: LABinOp -> ModelExprF a -> ModelExprF a -> ModelExprF a
  -- | Binary operator for ordering expressions (less than, greater than, etc.).
  OrdBinaryOp   :: OrdBinOp -> ModelExprF a -> ModelExprF a -> ModelExprF a
  -- | Space-related binary operations.
  SpaceBinaryOp :: SpaceBinOp -> ModelExprF a -> ModelExprF a -> ModelExprF a
  -- | Statement-related binary operations.
  StatBinaryOp  :: StatBinOp -> ModelExprF a -> ModelExprF a -> ModelExprF a
  -- | Binary operator for @Vector x Vector -> Vector@ operations (cross product).
  VVVBinaryOp   :: VVVBinOp -> ModelExprF a -> ModelExprF a -> ModelExprF a
  -- | Binary operator for @Vector x Vector -> Number@ operations (dot product).
  VVNBinaryOp   :: VVNBinOp -> ModelExprF a -> ModelExprF a -> ModelExprF a
  -- | Binary operator for @Number x Vector -> Vector@ operations (scaling).
  NVVBinaryOp   :: NVVBinOp -> ModelExprF a -> ModelExprF a -> ModelExprF a
  -- | Set operator for Element + Set -> Set
  ESSBinaryOp :: ESSBinOp -> ModelExprF a -> ModelExprF a -> ModelExprF a
  -- | Set operator for Element + Set -> Bool
  ESBBinaryOp :: ESBBinOp -> ModelExprF a -> ModelExprF a -> ModelExprF a

  -- | Operators are generalized arithmetic operators over a 'DomainDesc'
  --   of an 'Expr'.  Could be called BigOp.
  --   ex: Summation is represented via 'Add' over a discrete domain.
  Operator :: AssocArithOper -> DomainDesc t (ModelExprF a) (ModelExprF a) -> ModelExprF a -> ModelExprF a
  -- | A different kind of 'IsIn'. An identifier is an element of an interval.
  RealI    :: a -> RealInterval (ModelExprF a) (ModelExprF a) -> ModelExprF a

  -- | Universal quantification
  ForAll   :: a -> Space -> ModelExprF a -> ModelExprF a

-- | Model expressions whose identifiers are 'UID's.
type ModelExpr = ModelExprF UID

-- instance Num Expr where
--   (Int 0)        + b              = b
--   a              + (Int 0)        = a
--   (AssocA Add l) + (AssocA Add m) = AssocA Add (l ++ m)
--   (AssocA Add l) + b              = AssocA Add (l ++ [b])
--   a              + (AssocA Add l) = AssocA Add (a : l)
--   a              + b              = AssocA Add [a, b]

--   (AssocA Mul l) * (AssocA Mul m) = AssocA Mul (l ++ m)
--   (AssocA Mul l) * b              = AssocA Mul (l ++ [b])
--   a              * (AssocA Mul l) = AssocA Mul (a : l)
--   a              * b              = AssocA Mul [a, b]

--   a - b = ArithBinaryOp Subt a b

--   fromInteger = Int
--   abs         = UnaryOp Abs
--   negate      = UnaryOp Neg

--   -- this is a Num wart
--   signum _ = error "should not use signum in expressions"

-- | Expressions are equal if their constructors and contents are equal.
instance Eq ModelExpr where
  Lit l               == Lit r               =   l == r
  AssocA o1 l1        == AssocA o2 l2        =  o1 == o2 && l1 == l2
  AssocB o1 l1        == AssocB o2 l2        =  o1 == o2 && l1 == l2
  Deriv a t1 b c      == Deriv d t2 e f      =   a == d && t1 == t2 && b == e && c == f
  C a                 == C b                 =   a == b
  FCall a b           == FCall c d           =   a == c && b == d
  Case a b            == Case c d            =   a == c && b == d
  UnaryOp a b         == UnaryOp c d         =   a == c && b == d
  UnaryOpB a b        == UnaryOpB c d        =   a == c && b == d
  UnaryOpVV a b       == UnaryOpVV c d       =   a == c && b == d
  UnaryOpVN a b       == UnaryOpVN c d       =   a == c && b == d
  ArithBinaryOp o a b == ArithBinaryOp p c d =   o == p && a == c && b == d
  EqBinaryOp o a b    == EqBinaryOp p c d    =   o == p && a == c && b == d
  OrdBinaryOp o a b   == OrdBinaryOp p c d   =   o == p && a == c && b == d
  SpaceBinaryOp o a b == SpaceBinaryOp p c d =   o == p && a == c && b == d
  StatBinaryOp o a b  == StatBinaryOp p c d  =   o == p && a == c && b == d
  LABinaryOp o a b    == LABinaryOp p c d    =   o == p && a == c && b == d
  VVVBinaryOp o a b   == VVVBinaryOp p c d   =   o == p && a == c && b == d
  VVNBinaryOp o a b   == VVNBinaryOp p c d   =   o == p && a == c && b == d
  ESSBinaryOp o a b   == ESSBinaryOp p c d   =   o == p && a == c && b == d
  ESBBinaryOp o a b   == ESBBinaryOp p c d   =   o == p && a == c && b == d
  _                   == _                   =   False
-- ^ TODO: This needs to add more equality checks

-- instance Fractional Expr where
--   a / b = ArithBinaryOp Frac a b
--   fromRational r = ArithBinaryOp Frac (fromInteger $ numerator   r)
--                                       (fromInteger $ denominator r)

instance LiteralC (ModelExprF a) where
  int = Lit . int
  str = Lit . str
  dbl = Lit . dbl
  exactDbl = Lit . exactDbl
  perc l r = Lit $ perc l r

-- * Traversal

-- | Visits every identifier (the @a@ in 'Deriv', 'C', 'FCall', 'RealI' and
-- 'ForAll'), in the order the old @meNames@ listed them.
instance Functor ModelExprF where
  fmap = fmapDefault

instance Foldable ModelExprF where
  foldMap = foldMapDefault

instance Traversable ModelExprF where
  traverse f = go
    where
      go (Lit l)                = pure (Lit l)
      go (Spc sp)               = pure (Spc sp)
      go (AssocA o es)          = AssocA o <$> traverse go es
      go (AssocB o es)          = AssocB o <$> traverse go es
      go (AssocC o es)          = AssocC o <$> traverse go es
      go (Deriv n t e u)        = flip (Deriv n t) <$> f u <*> go e
      go (C c)                  = C <$> f c
      go (FCall fn args)        = FCall <$> f fn <*> traverse go args
      go (Case cmp brs)         = (\cs rs -> Case cmp (zip cs rs))
                                    <$> traverse (go . fst) brs
                                    <*> traverse (go . snd) brs
      go (Matrix rows)          = Matrix <$> traverse (traverse go) rows
      go (Set sp es)            = Set sp <$> traverse go es
      go (Variable nm e)        = Variable nm <$> go e
      go (UnaryOp o e)          = UnaryOp o <$> go e
      go (UnaryOpB o e)         = UnaryOpB o <$> go e
      go (UnaryOpVV o e)        = UnaryOpVV o <$> go e
      go (UnaryOpVN o e)        = UnaryOpVN o <$> go e
      go (ArithBinaryOp o a b)  = ArithBinaryOp o <$> go a <*> go b
      go (EqBinaryOp o a b)     = EqBinaryOp o <$> go a <*> go b
      go (LABinaryOp o a b)     = LABinaryOp o <$> go a <*> go b
      go (OrdBinaryOp o a b)    = OrdBinaryOp o <$> go a <*> go b
      go (SpaceBinaryOp o a b)  = SpaceBinaryOp o <$> go a <*> go b
      go (StatBinaryOp o a b)   = StatBinaryOp o <$> go a <*> go b
      go (VVVBinaryOp o a b)    = VVVBinaryOp o <$> go a <*> go b
      go (VVNBinaryOp o a b)    = VVNBinaryOp o <$> go a <*> go b
      go (NVVBinaryOp o a b)    = NVVBinaryOp o <$> go a <*> go b
      go (ESSBinaryOp o a b)    = ESSBinaryOp o <$> go a <*> go b
      go (ESBBinaryOp o a b)    = ESBBinaryOp o <$> go a <*> go b
      go (Operator o dom body)  = flip (Operator o) <$> go body <*> bitraverse go go dom
      go (RealI c ri)           = RealI <$> f c <*> bitraverse go go ri
      go (ForAll c sp e)        = ForAll <$> f c <*> pure sp <*> go e

-- * Chunk references

instance HasChunkRefs ModelExpr where
  chunkRefs = DSet.fromList . toList
  {-# INLINABLE chunkRefs #-}

-- * ExprC instance

instance ExprC ModelExpr where
  lit = Lit

  -- | Smart constructor for equating two expressions.
  ($=)  = EqBinaryOp Eq
  -- | Smart constructor for showing that two expressions are not equal.
  ($!=) = EqBinaryOp NEq

  -- | Smart constructor for ordering two equations.
  -- | Less than.
  ($<)  = OrdBinaryOp Lt
  -- | Greater than.
  ($>)  = OrdBinaryOp Gt
  -- | Less than or equal to.
  ($<=) = OrdBinaryOp LEq
  -- | Greater than or equal to.
  ($>=) = OrdBinaryOp GEq

  -- | Smart constructor for the dot product of two equations.
  ($.) = VVNBinaryOp Dot

  -- | Add two expressions.
  ($+) (Lit (Int 0)) r = r
  ($+) l (Lit (Int 0)) = l
  ($+) (Lit (Dbl 0)) r = r
  ($+) l (Lit (Dbl 0)) = l
  ($+) l (Lit (ExactDbl 0)) = l
  ($+) (Lit (ExactDbl 0)) r = r
  ($+) (AssocA Add l) (AssocA Add r) = AssocA Add (l <> r)
  ($+) (AssocA Add l) r = AssocA Add (l <> [r])
  ($+) l (AssocA Add r) = AssocA Add (l : r)
  ($+) l r = AssocA Add [l, r]

  -- | Multiply two expressions.
  ($*) (Lit (Int 1)) r = r
  ($*) l (Lit (Int 1)) = l
  ($*) (Lit (Dbl 1.0)) r = r
  ($*) l (Lit (Dbl 1.0)) = l
  ($*) l (Lit (ExactDbl 1)) = l
  ($*) (Lit (ExactDbl 1)) r = r
  ($*) (AssocA Mul l) (AssocA Mul r) = AssocA Mul (l <> r)
  ($*) (AssocA Mul l) r = AssocA Mul (l <> [r])
  ($*) l (AssocA Mul r) = AssocA Mul (l : r)
  ($*) l r = AssocA Mul [l,r]
  -- | Smart constructor for subtracting two expressions.
  ($-) = ArithBinaryOp Subt
  -- | Smart constructor for dividing two expressions.
  ($/) = ArithBinaryOp Frac
  -- | Smart constructor for rasing the first expression to the power of the second.
  ($^) = ArithBinaryOp Pow

  -- | Smart constructor for the boolean /and/ operator.
  a $&& b = AssocB And [a, b]
  -- | Smart constructor for the boolean /or/ operator.
  a $|| b = AssocB Or  [a, b]

  in' = ESBBinaryOp SContains

  -- | Smart constructor for taking the absolute value of an expression.
  abs_ = UnaryOp Abs

  -- | Smart constructor for negating an expression.
  neg = UnaryOp Neg

  -- | Smart constructor to take the log of an expression.
  log = UnaryOp Log

  -- | Smart constructor to take the ln of an expression.
  ln = UnaryOp Ln

  -- | Smart constructor to take the square root of an expression.
  sqrt = UnaryOp Sqrt

  -- | Smart constructor to apply sin to an expression.
  sin = UnaryOp Sin

  -- | Smart constructor to apply cos to an expression.
  cos = UnaryOp Cos

  -- | Smart constructor to apply tan to an expression.
  tan = UnaryOp Tan

  -- | Smart constructor to apply sec to an expression.
  sec = UnaryOp Sec

  -- | Smart constructor to apply csc to an expression.
  csc = UnaryOp Csc

  -- | Smart constructor to apply cot to an expression.
  cot = UnaryOp Cot

  -- | Smart constructor to apply arcsin to an expression.
  arcsin = UnaryOp Arcsin

  -- | Smart constructor to apply arccos to an expression.
  arccos = UnaryOp Arccos

  -- | Smart constructor to apply arctan to an expression.
  arctan = UnaryOp Arctan

  -- | Smart constructor for the exponential (base e) function.
  exp = UnaryOp Exp

  -- | Smart constructor for calculating the dimension of a vector.
  dim = UnaryOpVN Dim

  -- | Smart constructor for calculating the normal form of a vector.
  norm = UnaryOpVN Norm

  -- | Smart constructor for negating vectors.
  negVec = UnaryOpVV NegV
  -- | More general scaling
  vScale = NVVBinaryOp Scale

  -- | Smart constructor for applying logical negation to an expression.
  not_ = UnaryOpB Not

  -- | Smart constructor for indexing.
  idx = LABinaryOp Index

  -- | Smart constructor for indexing.
  idxOf = LABinaryOp IndexOf

  -- | Integrate over some expression with bounds (∫).
  defint v low high = Operator Add (BoundedDD v Continuous low high)

  -- | Sum over some expression with bounds (∑).
  defsum v low high = Operator Add (BoundedDD v Discrete low high)

  -- | Product over some expression with bounds (∏).
  defprod v low high = Operator Mul (BoundedDD v Discrete low high)

  -- | Smart constructor for 'real interval' membership.
  realInterval c = RealI (c ^. uid)

  -- | Euclidean function : takes a vector and returns the sqrt of the sum-of-squares.
  euclidean = sqrt . foldr1 ($+) . fmap square

  -- | Smart constructor to cross product two expressions.
  cross = VVVBinaryOp Cross

  -- | Adding vectors
  vAdd  = VVVBinaryOp VAdd
  -- | Subtracting vectors
  vSub  = VVVBinaryOp VSub

  -- | Smart constructor for case statements with a complete set of cases.
  completeCase = Case Complete

  -- | Smart constructor for case statements with an incomplete set of cases.
  incompleteCase = Case Incomplete

  matrix = Matrix

  set' = Set
  -- | Applies a given function with a list of parameters.
  apply f [] = sy f
  apply f ps = FCall (f ^. uid) ps

  -- Note how |sy| 'enforces' having a symbol
  -- | Create an 'Expr' from a 'Symbol'ic Chunk.
  sy x = C (x ^. uid)
