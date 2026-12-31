-- | The Drasil Expression language
module Language.Drasil.Expr.Lang (
  Relation, ArithBinOp(..), EqBinOp(..), LABinOp(..), OrdBinOp(..),
  VVVBinOp(..), VVNBinOp(..), NVVBinOp(..), ESSBinOp(..), ESBBinOp(..),
  AssocConcatOper(..), AssocArithOper(..), AssocBoolOper(..), UFunc(..),
  UFuncB(..), UFuncVV(..), UFuncVN(..), Completeness(..), Expr, ExprF(..),
  syUID
) where

import Prelude hiding (sqrt)
import Data.Bitraversable (bitraverse)
import Data.Foldable (toList)
import qualified Data.Set as DSet
import Data.Traversable (fmapDefault, foldMapDefault)

import Control.Lens ((^.))

import Drasil.Database (UID, HasChunkRefs(..), HasUID(..))

import Language.Drasil.Expr.Class (ExprC(..), square)
import Language.Drasil.Expr.Literal.Class (LiteralC (..))
import Language.Drasil.Expr.Literal (Literal (..))
import Language.Drasil.Nugget.Domains (DiscreteDomainDesc, DomainDesc(BoundedDD), RTopology(..))
import Language.Drasil.Nugget.Intervals (RealInterval(..))
import Language.Drasil.Nugget.Space (Space)

-- * Expression Types

-- | A relation is just an expression ('Expr').
type Relation = Expr

-- Binary functions

-- | Arithmetic operators (fractional, power, and subtraction).
data ArithBinOp = Frac | Pow | Subt
  deriving Eq

-- | Equality operators (equal or not equal).
data EqBinOp = Eq | NEq
  deriving Eq

-- | Index operator. `Index` represents accessing an element at a specific
-- index, while `IndexOf` represents finding the index of a specific element.
data LABinOp = Index | IndexOf
  deriving Eq

-- | Ordered binary operators (less than, greater than, less than or equal to, greater than or equal to).
data OrdBinOp = Lt | Gt | LEq | GEq
  deriving Eq

-- | @Vector x Vector -> Vector@ binary operations (cross product, addition, subtraction).
data VVVBinOp = Cross | VAdd | VSub
  deriving Eq

-- | @Vector x Vector -> Number@ binary operations (dot product).
data VVNBinOp = Dot
  deriving Eq

-- | @Number x Vector -> Vector@ binary operations (scaling).
data NVVBinOp = Scale
  deriving Eq

-- | Element + Set -> Set
data ESSBinOp = SAdd | SRemove
  deriving Eq

-- | Element + Set -> Bool
data ESBBinOp = SContains
  deriving Eq

data AssocConcatOper = SUnion
  deriving Eq

-- | Associative operators (adding and multiplication). Also specifies whether it is for integers or for real numbers.
data AssocArithOper = Add | Mul
  deriving Eq

-- | Associative boolean operators (and, or).
data AssocBoolOper = And | Or
  deriving Eq

-- | Unary functions (abs, log, ln, sin, etc.).
data UFunc = Abs | Log | Ln | Sin | Cos | Tan | Sec | Csc | Cot | Arcsin
  | Arccos | Arctan | Exp | Sqrt | Neg | MakeRef
  deriving (Eq, Show)

-- | @Bool -> Bool@ operators.
data UFuncB = Not
  deriving Eq

-- | @Vector -> Vector@ operators.
data UFuncVV = NegV
  deriving Eq

-- | @Vector -> Number@ operators.
data UFuncVN = Norm | Dim
  deriving Eq

-- | For case expressions (either complete or incomplete).
data Completeness = Complete | Incomplete
  deriving Eq

-- ** Expr

-- | Expression language where all terms are supposed to be 'well understood'
--   (i.e., have a definite meaning). Right now, this coincides with
--   "having a definite value", but should not be restricted to that.
--   The parameter @a@ is the type of the identifiers the expression refers to.
data ExprF a where
  -- | Brings a literal into the expression language.
  Lit :: Literal -> ExprF a
  -- | Takes an associative arithmetic operator with a list of expressions.
  AssocA   :: AssocArithOper -> [ExprF a] -> ExprF a
  -- | Takes an associative boolean operator with a list of expressions.
  AssocB   :: AssocBoolOper  -> [ExprF a] -> ExprF a

  AssocC   :: AssocConcatOper -> [ExprF a] -> ExprF a
  -- | C stands for "Chunk", for referring to a chunk in an expression.
  --   Implicitly assumes that the chunk has a symbol.
  C        :: a -> ExprF a
  -- | Function applications.
  FCall    :: a -> [ExprF a] -> ExprF a
  -- | For multi-case expressions, each pair represents one case.
  Case     :: Completeness -> [(ExprF a, ExprF a)] -> ExprF a
  -- | Represents a matrix of expressions.
  Matrix   :: [[ExprF a]] -> ExprF a
  -- | Represents a set of expressions
  Set      :: Space -> [ExprF a] -> ExprF a
  -- | used to refernce the (name + type = variable )
  Variable :: String -> ExprF a -> ExprF a
  -- | Unary operation for most functions (eg. sin, cos, log, etc.).
  UnaryOp       :: UFunc -> ExprF a -> ExprF a
  -- | Unary operation for @Bool -> Bool@ operations.
  UnaryOpB      :: UFuncB -> ExprF a -> ExprF a
  -- | Unary operation for @Vector -> Vector@ operations.
  UnaryOpVV     :: UFuncVV -> ExprF a -> ExprF a
  -- | Unary operation for @Vector -> Number@ operations.
  UnaryOpVN     :: UFuncVN -> ExprF a -> ExprF a

  -- | Binary operator for arithmetic between expressions (fractional, power, and subtraction).
  ArithBinaryOp :: ArithBinOp -> ExprF a -> ExprF a -> ExprF a
  -- | Binary operator for equality between expressions.
  EqBinaryOp    :: EqBinOp -> ExprF a -> ExprF a -> ExprF a
  -- | Binary operator for indexing two expressions.
  LABinaryOp    :: LABinOp -> ExprF a -> ExprF a -> ExprF a
  -- | Binary operator for ordering expressions (less than, greater than, etc.).
  OrdBinaryOp   :: OrdBinOp -> ExprF a -> ExprF a -> ExprF a
  -- | Binary operator for @Vector x Vector -> Vector@ operations (cross product).
  VVVBinaryOp   :: VVVBinOp -> ExprF a -> ExprF a -> ExprF a
  -- | Binary operator for @Vector x Vector -> Number@ operations (dot product).
  VVNBinaryOp   :: VVNBinOp -> ExprF a -> ExprF a -> ExprF a
  -- | Binary operator for @Expr x Vector -> Vector@ operations (scaling).
  NVVBinaryOp   :: NVVBinOp -> ExprF a -> ExprF a -> ExprF a
  -- | Set operator for Element + Set -> Set
  ESSBinaryOp :: ESSBinOp -> ExprF a -> ExprF a -> ExprF a
  -- | Set operator for Element + Set -> Bool
  ESBBinaryOp :: ESBBinOp -> ExprF a -> ExprF a -> ExprF a
  -- | Operators are generalized arithmetic operators over a 'DomainDesc'
  --   of an 'Expr'.  Could be called BigOp.
  --   ex: Summation is represented via 'Add' over a discrete domain.
  Operator :: AssocArithOper -> DiscreteDomainDesc (ExprF a) (ExprF a) -> ExprF a -> ExprF a
  -- | A different kind of 'IsIn'. An identifier is an element of an interval.
  RealI    :: a -> RealInterval (ExprF a) (ExprF a) -> ExprF a

-- | Expressions whose identifiers are 'UID's.
type Expr = ExprF UID

-- | Variable expression from a bare 'UID'.
syUID :: UID -> Expr
syUID = C

-- | Expressions are equal if their constructors and contents are equal.
instance Eq Expr where
  Lit a               == Lit b               =   a == b
  AssocA o1 l1        == AssocA o2 l2        =  o1 == o2 && l1 == l2
  AssocB o1 l1        == AssocB o2 l2        =  o1 == o2 && l1 == l2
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
  LABinaryOp o a b    == LABinaryOp p c d    =   o == p && a == c && b == d
  VVVBinaryOp o a b   == VVVBinaryOp p c d   =   o == p && a == c && b == d
  VVNBinaryOp o a b   == VVNBinaryOp p c d   =   o == p && a == c && b == d
  NVVBinaryOp o a b   == NVVBinaryOp p c d   =   o == p && a == c && b == d
  ESSBinaryOp o a b   == ESSBinaryOp p c d   =   o == p && a == c && b == d
  ESBBinaryOp o a b   == ESBBinaryOp p c d   =   o == p && a == c && b == d
  _                   == _                   =   False
-- ^ TODO: This needs to add more equality checks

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

-- instance Fractional Expr where
--   a / b = ArithBinaryOp Frac a b
--   fromRational r = ArithBinaryOp Frac (fromInteger $ numerator   r)
--                                       (fromInteger $ denominator r)

instance ExprC Expr where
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
  ($*) l r = AssocA Mul [l, r]

  -- | Smart constructor for subtracting two expressions.
  ($-) = ArithBinaryOp Subt
  -- | Smart constructor for dividing two expressions.
  ($/) n (Lit (Int 1)) = n
  ($/) n (Lit (Dbl 1.0)) = n
  ($/) n (Lit (ExactDbl 1)) = n
  ($/) n d = ArithBinaryOp Frac n d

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
  -- | And more general scaling
  vScale = NVVBinaryOp Scale

  -- | Smart constructor for applying logical negation to an expression.
  not_ = UnaryOpB Not

  -- | Smart constructor for indexing.
  idx = LABinaryOp Index

  idxOf = LABinaryOp IndexOf
  -- | Integrate over some expression with bounds (∫).
  defint v low high = Operator Add (BoundedDD v Continuous low high)

  -- | Sum over some expression with bounds (∑).
  defsum v low high = Operator Add (BoundedDD v Discrete low high)

  -- | Product over some expression with bounds (∏).
  defprod v low high = Operator Mul (BoundedDD v Discrete low high)

  -- | Smart constructor for 'real interval' membership.
  realInterval c = RealI (c ^. uid)

  -- TODO: Move euclidean to smart constructor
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

  -- | Create an 'Expr' from a 'Symbol'ic Chunk.
  sy x = C (x ^. uid)

instance LiteralC (ExprF a) where
  int = Lit . int
  str = Lit . str
  dbl = Lit . dbl
  exactDbl = Lit . exactDbl
  perc l r = Lit $ perc l r

-- * Traversal

-- | Visits every identifier (the @a@ in 'C', 'FCall' and 'RealI'), left to
-- right, and leaves the rest of the tree as it is.
instance Functor ExprF where
  fmap = fmapDefault

instance Foldable ExprF where
  foldMap = foldMapDefault

instance Traversable ExprF where
  traverse f = go
    where
      go (Lit l)                = pure (Lit l)
      go (AssocA o es)          = AssocA o <$> traverse go es
      go (AssocB o es)          = AssocB o <$> traverse go es
      go (AssocC o es)          = AssocC o <$> traverse go es
      go (C c)                  = C <$> f c
      go (FCall fn args)        = FCall <$> f fn <*> traverse go args
      go (Case cmp brs)         = Case cmp <$> traverse (bitraverse go go) brs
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
      go (VVVBinaryOp o a b)    = VVVBinaryOp o <$> go a <*> go b
      go (VVNBinaryOp o a b)    = VVNBinaryOp o <$> go a <*> go b
      go (NVVBinaryOp o a b)    = NVVBinaryOp o <$> go a <*> go b
      go (ESSBinaryOp o a b)    = ESSBinaryOp o <$> go a <*> go b
      go (ESBBinaryOp o a b)    = ESBBinaryOp o <$> go a <*> go b
      go (Operator o dom body)  = Operator o <$> bitraverse go go dom <*> go body
      go (RealI c ri)           = RealI <$> f c <*> bitraverse go go ri

-- * Chunk references

instance HasChunkRefs Expr where
  chunkRefs = DSet.fromList . toList
  {-# INLINABLE chunkRefs #-}
