{-# OPTIONS_GHC -fno-warn-redundant-constraints #-}
module Language.Drasil.Expr.Class (
  ExprC(..),
  frac, recip_,
  square, half,
  oneHalf, oneThird,
  apply1, apply2,
  m2x2, vec2D, dgnl2x2, rowVec, columnVec, mkSet,
  PExpr
) where

import Prelude hiding (sqrt, log, sin, cos, tan, exp)

import Drasil.Database (IsChunk)
import Data.List.Extras (toColumn)

import Language.Drasil.Expr.Literal
import Language.Drasil.Expr.Literal.Class (LiteralC(..))
import Language.Drasil.Nugget.Intervals (RealInterval)
import Language.Drasil.Nugget.Stages (Stage)
import Language.Drasil.Nugget.Symbol (Symbol, HasSymbol)
import Language.Drasil.Nugget.Space (Space)

-- | Smart constructor for fractions.
frac :: (ExprC r, LiteralC r) => Integer -> Integer -> r
frac n d = exactDbl n $/ exactDbl d

-- | Smart constructor for rational expressions (only in 1/x form).
recip_ :: (ExprC r, LiteralC r) => r -> r
recip_ denom = exactDbl 1 $/ denom

-- | Smart constructor to square a function.
square :: (ExprC r, LiteralC r) => r -> r
square x = x $^ exactDbl 2

-- | Smart constructor to half a function exactly.
half :: (ExprC r, LiteralC r) => r -> r
half x = x $/ exactDbl 2

-- | 1/2, as an expression.
oneHalf :: (ExprC r, LiteralC r) => r
oneHalf = frac 1 2

-- | 1/3rd, as an expression.
oneThird :: (ExprC r, LiteralC r) => r
oneThird = frac 1 3

-- | Similar to 'apply', but converts second argument into 'Symbol's.
apply1 :: (ExprC r, IsChunk f, HasSymbol f Stage, IsChunk a, HasSymbol a Stage) => f -> a -> r
apply1 f a = apply f [sy a]

-- | Similar to 'apply', but the applied function takes two parameters (which are both 'Symbol's).
apply2 :: (ExprC r, IsChunk f, HasSymbol f Stage, IsChunk a, HasSymbol a Stage, IsChunk b,
  HasSymbol b Stage)
    => f -> a -> b -> r
apply2 f a b = apply f [sy a, sy b]

-- | Create a two-by-two matrix from four given values. For example:
--
-- >>> m2x2 1 2 3 4
-- [ [1,2],
--   [3,4] ]
m2x2 :: ExprC r => r -> r -> r -> r -> r
m2x2 a b c d = matrix [[a,b],[c,d]]

mkSet :: ExprC r => Space -> [r] -> r
mkSet = set'

-- | Create a 2D vector (a matrix with two rows, one column). First argument is placed above the second.
vec2D :: ExprC r => r -> r -> r
vec2D a b = matrix [[a],[b]]

-- | Creates a diagonal two-by-two matrix. For example:
--
-- >>> dgnl2x2 1 2
-- [ [1, 0],
--   [0, 2] ]
dgnl2x2 :: (ExprC r, LiteralC r) => r -> r -> r
dgnl2x2 a = m2x2 a (int 0) (int 0)

-- | Create a row vector
rowVec :: ExprC r => [r] -> r
rowVec a = matrix [a]

-- | Create a column vector
columnVec :: ExprC r => [r] -> r
columnVec a = matrix $ toColumn a

class ExprC r where
  infixr 8 $^
  infixl 7 $/
  infixr 4 $=
  infixr 9 $&&
  infixr 9 $||
  lit :: Literal -> r

  -- * Binary Operators

  ($=), ($!=) :: r -> r -> r

  -- | Smart constructor for ordering two equations.
  ($<), ($>), ($<=), ($>=) :: r -> r -> r

  -- | Smart constructor for the dot product of two equations.
  ($.) :: r -> r -> r

  -- | Add two expressions.
  ($+) :: r -> r -> r

  -- | Multiply two expressions.
  ($*) :: r -> r -> r

  ($-), ($/), ($^) :: r -> r -> r

  ($&&), ($||) :: r -> r -> r

  -- | Smart constructor for set-theoretic membership relation. Added ' to avoid conflict.
  in' :: r -> r -> r

  -- | Smart constructor for taking the absolute value of an expression.
  abs_ :: r -> r

  -- | Smart constructor for negating an expression.
  neg :: r -> r

  -- | Smart constructor to take the log of an expression.
  log :: r -> r

  -- | Smart constructor to take the ln of an expression.
  ln :: r -> r

  -- | Smart constructor to take the square root of an expression.
  sqrt :: r -> r

  -- | Smart constructor to apply sin to an expression.
  sin :: r -> r

  -- | Smart constructor to apply cos to an expression.
  cos :: r -> r

  -- | Smart constructor to apply tan to an expression.
  tan :: r -> r

  -- | Smart constructor to apply sec to an expression.
  sec :: r -> r

  -- | Smart constructor to apply csc to an expression.
  csc :: r -> r

  -- | Smart constructor to apply cot to an expression.
  cot :: r -> r

  -- | Smart constructor to apply arcsin to an expression.
  arcsin :: r -> r

  -- | Smart constructor to apply arccos to an expression.
  arccos :: r -> r

  -- | Smart constructor to apply arctan to an expression.
  arctan :: r -> r

  -- | Smart constructor for the exponential (base e) function.
  exp :: r -> r

  -- | Smart constructor for calculating the dimension of a vector.
  dim :: r -> r

  -- | Smart constructor for calculating the normal form of a vector.
  norm :: r -> r

  -- | Smart constructor for negating vectors.
  negVec :: r -> r

  -- | Smart constructor for applying logical negation to an expression.
  not_ :: r -> r

  -- | Smart constructor for indexing.
  idx :: r -> r -> r

  -- | Smart constructor for indexOf. Finds the index of the first occurrence of a value in a list.
  idxOf :: r -> r -> r

  -- | Smart constructor for the summation, product, and integral functions over an interval.
  defint, defsum, defprod :: Symbol -> r -> r -> r -> r

  -- | Smart constructor for 'real interval' membership.
  realInterval :: IsChunk c => c -> RealInterval r r -> r

  -- | Euclidean function : takes a vector and returns the sqrt of the sum-of-squares.
  euclidean :: [r] -> r

  -- | Smart constructor to cross product two expressions.
  cross :: r -> r -> r

  -- | Smart constructor for vector scaling
  vScale :: r -> r -> r

  -- | Vector Addition
  vAdd :: r -> r -> r

  -- | Vector Subtraction
  vSub :: r -> r -> r

  -- | Smart constructor for case statements with a complete set of cases.
  completeCase :: [(r, r)] -> r

  -- | Smart constructor for case statements with an incomplete set of cases.
  incompleteCase :: [(r, r)] -> r

  -- | Create a matrix.
  matrix :: [[r]] -> r

  -- | Create a Set.
  set' :: Space -> [r] -> r

  -- | Applies a given function with a list of parameters.
  apply :: (IsChunk f, HasSymbol f Stage) => f -> [r] -> r

  -- Note how |sy| 'enforces' having a symbol
  -- | Create an 'Expr' from a 'Symbol'ic Chunk.
  sy :: (IsChunk c, HasSymbol c Stage) => c -> r

-- Useful synonym
type PExpr = forall r . (ExprC r, LiteralC r) => r

