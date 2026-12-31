module Drasil.Code.CodeExpr.Lang (
  CodeExpr, CodeExprF(..),
  eNames', eNamesRI
) where

import Prelude hiding (sqrt)
import Control.Lens ((^.))
import qualified Data.Set as DSet
import Data.Bifoldable (bifoldMap)
import Data.Bitraversable (bitraverse)
import Data.Foldable (toList)
import Data.Traversable (fmapDefault, foldMapDefault)

import Drasil.Database (UID, HasUID(..), HasChunkRefs(..))

import Language.Drasil.Expr.Development
  (Completeness(..), ArithBinOp(..), EqBinOp(..),
   LABinOp(..), OrdBinOp(..), EqBinOp(..),
   VVVBinOp(..), VVNBinOp(..), NVVBinOp(..), ESSBinOp(..), ESBBinOp(..),
   AssocArithOper(..), AssocBoolOper(..), AssocConcatOper(..),
   UFunc(..), UFuncB(..), UFuncVV(..), UFuncVN(..))
import Language.Drasil (ExprC(..), square, LiteralC(..), Space,
  RealInterval(..), DiscreteDomainDesc, DomainDesc(BoundedDD), RTopology(..))
import Language.Drasil.Literal.Development (Literal(..))

-- * CodeExpr

-- | Expression language where all terms also denote a term in GOOL
--   (i.e. translation is total and meaning preserving).
--   The parameter @a@ is the type of the identifiers the expression refers to.
data CodeExprF a where
  -- | Brings literals into the expression language.
  Lit      :: Literal -> CodeExprF a

  -- | Takes an associative arithmetic operator with a list of expressions.
  AssocA   :: AssocArithOper -> [CodeExprF a] -> CodeExprF a
  -- | Takes an associative boolean operator with a list of expressions.
  AssocB   :: AssocBoolOper  -> [CodeExprF a] -> CodeExprF a

  AssocC :: AssocConcatOper -> [CodeExprF a] -> CodeExprF a
  -- | C stands for "Chunk", for referring to a chunk in an expression.
  --   Implicitly assumes that the chunk has a symbol.
  C        :: a -> CodeExprF a
  -- | A function call accepts a list of parameters and a list of named parameters.
  --   For example
  --
  --   * F(x) is (FCall F [x] []).
  --   * F(x,y) would be (FCall F [x,y]).
  --   * F(x,n=y) would be (FCall F [x] [(n,y)]).
  FCall    :: a -> [CodeExprF a] -> [(a, CodeExprF a)] -> CodeExprF a
  -- | Actor creation given 'UID', parameters, and named parameters.
  New      :: a -> [CodeExprF a] -> [(a, CodeExprF a)] -> CodeExprF a
  -- | Message an actor:
  --
  --   * 1st 'UID' is the actor,
  --   * 2nd 'UID' is the method.
  Message  :: a -> a -> [CodeExprF a] -> [(a, CodeExprF a)] -> CodeExprF a
  -- | Access a field of an actor:
  --
  --   * 1st 'UID' is the actor,
  --   * 2nd 'UID' is the field.
  Field    :: a -> a -> CodeExprF a
  -- | For multi-case expressions, each pair represents one case.
  Case     :: Completeness -> [(CodeExprF a, CodeExprF a)] -> CodeExprF a
  -- | Represents a matrix of expressions.
  Matrix   :: [[CodeExprF a]] -> CodeExprF a
  -- | Represents a set of expressions
  Set      :: Space -> [CodeExprF a] -> CodeExprF a
  -- | used to refernce the (name + type = variable )
  Variable :: String -> CodeExprF a -> CodeExprF a
  -- | Unary operation for most functions (eg. sin, cos, log, etc.).
  UnaryOp       :: UFunc -> CodeExprF a -> CodeExprF a
  -- | Unary operation for @Bool -> Bool@ operations.
  UnaryOpB      :: UFuncB -> CodeExprF a -> CodeExprF a
  -- | Unary operation for @Vector -> Vector@ operations.
  UnaryOpVV     :: UFuncVV -> CodeExprF a -> CodeExprF a
  -- | Unary operation for @Vector -> Number@ operations.
  UnaryOpVN     :: UFuncVN -> CodeExprF a -> CodeExprF a

  -- | Binary operator for arithmetic between expressions (fractional, power, and subtraction).
  ArithBinaryOp :: ArithBinOp -> CodeExprF a -> CodeExprF a -> CodeExprF a
  -- | Binary operator for equality between expressions.
  EqBinaryOp    :: EqBinOp -> CodeExprF a -> CodeExprF a -> CodeExprF a
  -- | Binary operator for indexing two expressions.
  LABinaryOp    :: LABinOp -> CodeExprF a -> CodeExprF a -> CodeExprF a
  -- | Binary operator for ordering expressions (less than, greater than, etc.).
  OrdBinaryOp   :: OrdBinOp -> CodeExprF a -> CodeExprF a -> CodeExprF a
  -- | Binary operator for @Vector x Vector -> Vector@ operations (cross product).
  VVVBinaryOp   :: VVVBinOp -> CodeExprF a -> CodeExprF a -> CodeExprF a
  -- | Binary operator for @Vector x Vector -> Number@ operations (dot product).
  VVNBinaryOp   :: VVNBinOp -> CodeExprF a -> CodeExprF a -> CodeExprF a
  -- | Binary operator for @Number x Vector -> Vector@ operations (scaling).
  NVVBinaryOp   :: NVVBinOp -> CodeExprF a -> CodeExprF a -> CodeExprF a
  -- | Set operator for Set + Set -> Set
  ESSBinaryOp :: ESSBinOp -> CodeExprF a -> CodeExprF a -> CodeExprF a
  -- | Set operator for Element + Set -> Bool
  ESBBinaryOp :: ESBBinOp -> CodeExprF a -> CodeExprF a -> CodeExprF a

  -- | Operators are generalized arithmetic operators over a 'DomainDesc'
  --   of an 'Expr'.  Could be called BigOp.
  --   ex: Summation is represented via 'Add' over a discrete domain.
  Operator :: AssocArithOper -> DiscreteDomainDesc (CodeExprF a) (CodeExprF a) -> CodeExprF a -> CodeExprF a
  -- | The expression is an element of a space.
  -- IsIn     :: Expr -> Space -> Expr
  -- | A different kind of 'IsIn'. A 'UID' is an element of an interval.
  RealI    :: a -> RealInterval (CodeExprF a) (CodeExprF a) -> CodeExprF a

-- | Code expressions whose identifiers are 'UID's.
type CodeExpr = CodeExprF UID

instance LiteralC (CodeExprF a) where
  str      = Lit . str
  int      = Lit . int
  dbl      = Lit . dbl
  exactDbl = Lit . exactDbl
  perc l r = Lit $ perc l r

instance ExprC CodeExpr where
  lit = Lit

  -- | Smart constructor for equating two expressions.
  ($=) = EqBinaryOp Eq
  -- | Smart constructor for showing that two expressions are not equal.
  ($!=) = EqBinaryOp NEq

  -- | Smart constructor for ordering two equations.
  -- | Less than.
  ($<) = OrdBinaryOp Lt
  -- | Greater than.
  ($>) = OrdBinaryOp Gt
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

  -- | Euclidean function : takes a vector and returns the sqrt of the sum-of-squares.
  euclidean = sqrt . foldr1 ($+) . fmap square

  -- | Smart constructor to cross product two expressions.
  cross = VVVBinaryOp Cross

  -- | Adding vectors
  vAdd = VVVBinaryOp VAdd
  -- | Subtracting vectors
  vSub = VVVBinaryOp VSub

  -- | Smart constructor for case statements with a complete set of cases.
  completeCase = Case Complete

  -- | Smart constructor for case statements with an incomplete set of cases.
  incompleteCase = Case Incomplete

  matrix = Matrix

  set' = Set
  -- | Applies a given function with a list of parameters.
  apply f [] = sy f
  apply f ps = FCall (f ^. uid) ps []

  -- Note how |sy| 'enforces' having a symbol
  -- | Create an 'Expr' from a 'Symbol'ic Chunk.
  sy x = C (x ^. uid)

-- * Traversal

-- | Visits every identifier, in the order the old @eNames@ listed them.
instance Functor CodeExprF where
  fmap = fmapDefault

instance Foldable CodeExprF where
  foldMap = foldMapDefault

instance Traversable CodeExprF where
  traverse f = go
    where
      go (Lit l)                = pure (Lit l)
      go (AssocA o es)          = AssocA o <$> traverse go es
      go (AssocB o es)          = AssocB o <$> traverse go es
      go (AssocC o es)          = AssocC o <$> traverse go es
      go (C c)                  = C <$> f c
      go (FCall fn xs ns)       = (\h args keys vals -> FCall h args (zip keys vals))
                                    <$> f fn
                                    <*> traverse go xs
                                    <*> traverse (f . fst) ns
                                    <*> traverse (go . snd) ns
      go (New cls xs ns)        = (\k args keys vals -> New k args (zip keys vals))
                                    <$> f cls
                                    <*> traverse go xs
                                    <*> traverse (f . fst) ns
                                    <*> traverse (go . snd) ns
      go (Message obj mth xs ns) = (\o m args keys vals -> Message o m args (zip keys vals))
                                    <$> f obj
                                    <*> f mth
                                    <*> traverse go xs
                                    <*> traverse (f . fst) ns
                                    <*> traverse (go . snd) ns
      go (Field obj fld)        = Field <$> f obj <*> f fld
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
      go (VVVBinaryOp o a b)    = VVVBinaryOp o <$> go a <*> go b
      go (VVNBinaryOp o a b)    = VVNBinaryOp o <$> go a <*> go b
      go (NVVBinaryOp o a b)    = NVVBinaryOp o <$> go a <*> go b
      go (ESSBinaryOp o a b)    = ESSBinaryOp o <$> go a <*> go b
      go (ESBBinaryOp o a b)    = ESBBinaryOp o <$> go a <*> go b
      go (Operator o dom body)  = flip (Operator o) <$> go body <*> bitraverse go go dom
      go (RealI c ri)           = RealI <$> f c <*> bitraverse go go ri

-- * Chunk references

instance HasChunkRefs CodeExpr where
  chunkRefs = DSet.fromList . toList
  {-# INLINABLE chunkRefs #-}

-- | Generic traversal of everything that could come from an interval to names (similar to 'toList').
eNamesRI :: RealInterval CodeExpr CodeExpr -> [UID]
eNamesRI = bifoldMap toList toList

-- | Like 'toList', but without the UIDs of functions: the function in 'FCall',
-- the actor in 'New' and the method in 'Message'. Values of named arguments
-- still go through 'toList', so function UIDs inside them are kept.
--
-- This is hand-written, not uniform with 'toList': it has to tell function UIDs
-- from variable UIDs, and a plain 'UID' does not carry that. FIXME: filter
-- after the fact once that information is available.
eNames' :: CodeExpr -> [UID]
eNames' (AssocA _ l)          = concatMap eNames' l
eNames' (AssocB _ l)          = concatMap eNames' l
eNames' (AssocC _ l)          = concatMap eNames' l
eNames' (C c)                 = [c]
eNames' Lit{}                 = []
eNames' (FCall _ x ns)        = concatMap eNames' x <> fmap fst ns <>
                               concatMap (toList . snd) ns
eNames' (New _ x ns)          = concatMap eNames' x <> fmap fst ns <>
                               concatMap (toList . snd) ns
eNames' (Message a _ x ns)    = a : concatMap eNames' x <> fmap fst ns <>
                               concatMap (toList . snd) ns
eNames' (Field o f)           = [o, f]
eNames' (Case _ ls)           = concatMap (eNames' . fst) ls <>
                               concatMap (eNames' . snd) ls
eNames' (UnaryOp _ u)         = eNames' u
eNames' (UnaryOpB _ u)        = eNames' u
eNames' (UnaryOpVV _ u)       = eNames' u
eNames' (UnaryOpVN _ u)       = eNames' u
eNames' (ArithBinaryOp _ a b) = eNames' a <> eNames' b
eNames' (EqBinaryOp _ a b)    = eNames' a <> eNames' b
eNames' (LABinaryOp _ a b)    = eNames' a <> eNames' b
eNames' (OrdBinaryOp _ a b)   = eNames' a <> eNames' b
eNames' (VVVBinaryOp _ a b)   = eNames' a <> eNames' b
eNames' (VVNBinaryOp _ a b)   = eNames' a <> eNames' b
eNames' (NVVBinaryOp _ a b)   = eNames' a <> eNames' b
eNames' (ESSBinaryOp _ el st) = eNames' el <> eNames' st
eNames' (ESBBinaryOp _ el st) = eNames' el <> eNames' st
eNames' (Operator _ dom body) = eNames' body <> eNamesDD' dom
eNames' (Matrix a)            = concatMap (concatMap eNames') a
eNames' (Set _ a)             = concatMap eNames' a
eNames' (Variable _ e)        = eNames' e
eNames' (RealI c b)           = c : eNamesRI' b

-- | Generic traversal of everything that could come from an interval to names without functions (similar to 'eNames'').
eNamesRI' :: RealInterval CodeExpr CodeExpr -> [UID]
eNamesRI' (Bounded il iu) = eNames' (snd il) <> eNames' (snd iu)
eNamesRI' (UpTo iu)       = eNames' (snd iu)
eNamesRI' (UpFrom il)     = eNames' (snd il)

eNamesDD' :: DiscreteDomainDesc CodeExpr CodeExpr -> [UID]
eNamesDD' (BoundedDD _ _ lo hi) = eNames' lo <> eNames' hi
