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
import Data.Either (fromRight, rights)
import Data.Foldable (toList)
import qualified Data.Foldable as NE
import Data.List (nub)
import qualified Data.Set as DSet
import Data.Traversable (fmapDefault, foldMapDefault)

import Control.Lens ((^.))

import Drasil.Database (UID, HasChunkRefs(..), HasUID(..))

import Language.Drasil.Expr.Class (ExprC(..), square)
import Language.Drasil.Expr.Literal.Class (LiteralC (..))
import Language.Drasil.Expr.Literal (Literal (..))
import Language.Drasil.Domains (DiscreteDomainDesc, DomainDesc(BoundedDD), RTopology(..))
import Language.Drasil.Intervals (RealInterval(..))
import Language.Drasil.Nugget.Space (Space,
  assertVector, assertNumericVector, assertNumeric, assertFunction,
  assertNonNatNumVector, assertRealVector, assertEquivNumeric, assertNonNatNumeric,
  assertIndexLike, assertSet, assertReal, assertBoolean)
import qualified Language.Drasil.Nugget.Space as S
import Language.Drasil.WellTyped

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

-- Helper class for pretty-printing errors (should move from here)
-- We don't want to (ab)use Show for this
class Pretty p where
  pretty :: p -> String

instance Pretty VVVBinOp where
  pretty Cross = "cross product"
  pretty VAdd  = "vector addition"
  pretty VSub  = "vector subtraction"

instance LiteralC (ExprF a) where
  int = Lit . int
  str = Lit . str
  dbl = Lit . dbl
  exactDbl = Lit . exactDbl
  perc l r = Lit $ perc l r

-- helper function for typechecking to help reduce duplication
vvvInfer :: TypingContext Space -> VVVBinOp -> Expr -> Expr -> Either TypeError Space
vvvInfer ctx op l r = do
  lt <- infer ctx l
  rt <- infer ctx r

  let msg dir sp = "Vector operation " <> pretty op <> " expects numeric vectors, but found `" <> sp <> "` on the " <> dir <> "-hand side."

  lsp <- assertNumericVector lt $ msg "left"
  rsp <- assertNumericVector rt $ msg "right"

  if op == VSub then
    assertNonNatNumeric lsp $ \sp ->
      "Vector subtraction expects both operands to be vectors of non-natural numbers. Received `" <> sp <> "`."
  else Right ()

  lsp ~== rsp $ \lt' rt' -> "Vector " <> pretty op <> " expects both operands to be of the same numeric type. Received `" <> lt' <> "` and `" <> rt' <> "`."

  pure lt

instance Typed Expr Space where
  check :: TypingContext Space -> Expr -> Space -> Either TypeError Space
  check = typeCheckByInfer

  infer :: TypingContext Space -> Expr -> Either TypeError Space
  infer cxt (Lit lit) = infer cxt lit

  infer cxt (AssocA _ (e:exs)) = do
    et <- infer cxt e
    assertNumeric et $
      \sp -> "Associative arithmetic operation expects numeric operands, but found `" <> sp <> "`."
    assertAllEq cxt exs et
        "Associative arithmetic operation expects all operands to be of the same type."
    pure et
  infer _ (AssocA Add _) = Left "Associative addition requires at least one operand."
  infer _ (AssocA Mul _) = Left "Associative multiplication requires at least one operand."

  infer cxt (AssocB _ exs) = do
    assertAllEq cxt exs S.Boolean $ "Associative boolean operation expects all operands to be of the same type (" <> show S.Boolean <> ")."
    pure S.Boolean

  infer cxt (AssocC _ (e:exs)) =
    case infer cxt e of
      Right spaceValue | spaceValue /= S.Void -> do
          assertAllEq cxt exs spaceValue
              "Associative arithmetic operation expects all operands to be of the same type."
          pure spaceValue
      Right r ->
          -- Handle the case when sp is a Left value but spaceValue is invalid
          Left ("Expected all operands in addition/multiplication to be numeric, but found " <> show r)
      Left l ->
          -- If sp is a Right value containing a TypeError
          Left l

  infer _ (AssocC SUnion _) = Left "Associative addition requires at least one operand."

  infer cxt (C uid) = inferFromContext cxt uid

  infer cxt (Variable _ n) = infer cxt n

  infer cxt (FCall uid exs) = do
    ft <- inferFromContext cxt uid
    (params, out) <- assertFunction ft $ \t -> "Function application on non-function `" <> show uid <> "` (" <> t <> ")."
    let exst = infer cxt <$> exs
    if NE.toList params == rights exst
      then pure out
      else Left $ "Function `" <> show uid <> "` expects parameters of types: " <> show params <> ", but received: " <> show (rights exst) <> "."

  infer   _ (Case _ []) = Left "Case contains no expressions, no type to infer."
  infer cxt (Case _ ers) = do
    let inferPair (e, r) = (,) <$> infer cxt e <*> infer cxt r
    ers' <- traverse inferPair ers -- fail and return immediately on first Left
    let (ets, rts) = unzip ers'
        rt = nub rts
        et = nub ets

    if rt /= [S.Boolean] then
      Left $ "Case contains expressions of different types: " <> show rt
    else if length et /= 1 then
      Left $ "Case contains expressions of different types: " <> show et
    else
      pure $ head et

  infer cxt (Matrix exss)
    | null exss = Left "Matrix has no rows."
    | null $ head exss = Left "Matrix has no columns."
    | allRowsHaveSameColumnsAndSpace = Right $ S.Matrix rows columns t
    | otherwise = Left "Not all rows have the same number of columns or the same value types."
    where
        rows = length exss
        columns = if rows > 0 then length $ head exss else 0
        sss = fmap (infer cxt) <$> exss
        expT = head $ head sss
        allRowsHaveSameColumnsAndSpace
          = either
              (\_ -> all (\ r -> length r == columns && all (== expT) r) sss)
              (const False) expT
        t = fromRight (error "Infer on Matrix had a strong expectation of Right-valued data.") expT -- This error should never occur.

  infer cxt (Set s es) = do
    ets <- traverse (infer cxt) es
    if all (== s) ets
      then pure s
      else Left $ "Set contains expressions of unexpected type: `" <> show (filter (/= s) ets) <> "`. Expected type: `" <> show s <> "`."

  infer cxt (UnaryOp uf e) = do
    et <- infer cxt e
    case uf of
      Abs -> do
        assertNonNatNumeric et (\sp -> "'Absolute value' operator only applies to non-natural numeric types. Received `" <> sp <> "`.")
        pure et
      Neg -> do
        assertNonNatNumeric et (\sp -> "'Negation' operator only applies to non-natural numeric types. Received `" <> sp <> "`.")
        pure et
      Exp -> do
        if et == S.Real || et == S.Integer
          then pure S.Real
          else Left $ "'Exponentiation' operator only applies to reals and integers. Received `" <> show et <> "`."
      x -> do
        if et == S.Real
          then pure S.Real
          else Left $ show x <> " operator only applies to Reals. Received `" <> show et <> "`."

  infer cxt (UnaryOpB Not e) = do
    et <- infer cxt e
    assertBoolean et (\sp -> "¬ on non-boolean operand of type: " <> sp <> ".")
    pure S.Boolean

  infer cxt (UnaryOpVV NegV e) = do
    et <- infer cxt e
    vet <- assertNonNatNumVector (\sp -> "Vector negation only applies to non-natural numeric vectors. Received `" <> sp <> "`.") et
    pure $ S.Vect vet

  infer cxt (UnaryOpVN Norm e) = do
    et <- infer cxt e
    assertRealVector et (\sp -> "Vector norm only applies to vectors of real numbers. Received `" <> sp <> "`.")
    pure S.Real

  infer cxt (UnaryOpVN Dim e) = do
    et <- infer cxt e
    _ <- assertVector et (\sp -> "Vector dimension only applies to vectors. Received `" <> sp <> "`.")
    pure S.Integer

  infer cxt (ArithBinaryOp Frac n d) = do
    nt <- infer cxt n
    dt <- infer cxt d
    assertEquivNumeric nt dt
      (\lt rt -> "Fractions/divisions should only be applied to the same numeric typed operands. Received `" <> lt <> "` / `" <> rt <> "`.")
    pure nt

  infer cxt (ArithBinaryOp Pow l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    if S.isBasicNumSpace lt && (lt == rt || (lt == S.Real && rt == S.Integer))
      then Right lt
      else Left $
        "Powers should only be applied to the same numeric type in both operands, or real base with integer exponent. Received `" <> show lt <> "` ^ `" <> show rt <> "`."

  infer cxt (ArithBinaryOp Subt l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    assertEquivNumeric
      lt rt
      (\ls rs -> "Subtraction should only be applied to the same numeric typed operands. Received `" <> ls <> "` - `" <> rs <> "`.")
    pure lt

  infer cxt (EqBinaryOp _ l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    lt ~== rt $ \lsp rsp -> "Both operands of an (in)equality (=/≠) must be of the same type. Received `" <> lsp <> "` & `" <> rsp <> "`."
    pure S.Boolean

  infer cxt (LABinaryOp Index l n) = do
    lt <- infer cxt l
    vet <- assertVector lt (\sp -> "List accessor expects a vector, but received `" <> sp <> "`.")

    nt <- infer cxt n
    assertIndexLike nt
      (\sp -> "List accessor expects an index-like type (Integer or Natural), but received `" <> sp <> "`.")

    pure vet

  infer cxt (LABinaryOp IndexOf l e) = do
    lt <- infer cxt l
    vet <- assertVector lt (\sp -> "List index-of expects a vector, but received `" <> sp <> "`.")

    et <- infer cxt e
    vet ~== et
      $ \ls rs -> "List index-of expects an element of the same type as the vector, but received `" <> ls <> "` and `" <> rs <> "`."

    pure S.Integer -- TODO: This can also be `S.Natural`, but we don't express that in the type system yet.

  infer cxt (OrdBinaryOp _ l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    let msg ls rs = "Ordering expression contains non-numeric operand. Received `" <> ls <> "` & `" <> rs <> "`."
    assertEquivNumeric lt rt msg
    pure S.Boolean

  infer cxt (NVVBinaryOp Scale l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    vet <- assertNumericVector rt
      (\sp -> "Vector scaling expects a numeric vector on the right-hand side, but found `" <> sp <> "`.")
    assertEquivNumeric lt vet
      (\ls rs -> "Vector scaling expects scalar and vector of scalars of the same type, but found `" <> ls <> "` over vector of `" <> rs <> "`s.")
    pure rt

  infer cxt (VVVBinaryOp o l r) = vvvInfer cxt o l r

  infer cxt (VVNBinaryOp Dot l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    let msg hand sp = "Vector dot product expects a numeric vector on the " <> hand <> "-hand side, but found `" <> sp <> "`."
    lvet <- assertNumericVector lt (msg "left")
    rvet <- assertNumericVector rt (msg "right")
    assertEquivNumeric lvet rvet
      (\ls rs -> "Vector dot product expects vectors of the same numeric type, but found `" <> ls <> "` and `" <> rs <> "`.")
    pure lvet

  infer cxt (ESSBinaryOp _ l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    set <- assertSet rt
      (\sp -> "Set add/subtract expects a set on the right-hand side, but found `" <> sp <> "`.")
    assertEquivNumeric lt set
      (\ls rs -> "Set add/subtract expects numeric set operands. Received `" <> ls <> "` / `" <> rs <> "`.")
    pure rt

  infer cxt (ESBBinaryOp SContains l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    set <- assertSet rt
      (\sp -> "Set contains expects a set on the right-hand side, but found `" <> sp <> "`.")
    assertEquivNumeric lt set
      (\ls rs -> "Set contains should only be applied to Set of numeric type. Received `" <> ls <> "` / `" <> rs <> "`.")
    pure S.Boolean

  infer cxt (Operator _ (BoundedDD _ _ bot top) body) = do
    botTy <- infer cxt bot
    topTy <- infer cxt top
    bodyTy <- infer cxt body

    assertNumeric bodyTy
      (\sp -> "'Big' operator body is not numeric, found: " <> sp <> ".")

    let msg dir sp = "'Big' operator range " <> dir <> " is not an index-like type (Integer or Natural), found: " <> sp <> "."

    assertIndexLike botTy (msg "start")
    assertIndexLike topTy (msg "stop")

    assertEquivNumeric botTy topTy
      (\ls rs -> "'Big' operator range expects start and stop to be of the same numeric type, but found `" <> ls <> "` and `" <> rs <> "`.")

    -- FIXME: We have a `Symbol` in the `S.BoundedDD` but it's not used in type-checking.
    pure bodyTy

  infer cxt (RealI uid ri) = do
    uidT <- inferFromContext cxt uid
    riT <- riTy ri
    assertReal uidT $
      \sp -> "Real interval expects variable to be of type Real, but received `" <> show uid <> "` of type `" <> sp <> "`."
    assertReal riT $
      \sp -> "Real interval expects interval bounds to be of type Real, but received: " <> sp <> "."
    pure S.Boolean
    where
      riTy :: RealInterval Expr Expr -> Either TypeError Space
      riTy (Bounded (_, lx) (_, rx)) = do
        lt <- infer cxt lx
        rt <- infer cxt rx
        let msg dir sp = "Bounded real interval " <> dir <> " is not a real number, found: " <> sp <> "."
        assertReal lt (msg "lower bound")
        assertReal rt (msg "upper bound")
        pure S.Real
      riTy (UpTo (_, x)) = infer cxt x
      riTy (UpFrom (_, x)) = infer cxt x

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
