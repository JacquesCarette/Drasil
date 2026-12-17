-- | A generic fold over 'CodeExpr'. Each case also receives the original
-- subexpression, so a handler can look at a child's shape without
-- re-matching the whole tree itself.
module Drasil.Code.CodeExpr.Fold (Sub, CodeExprAlg(..), paraCodeExpr) where

import Language.Drasil (DiscreteDomainDesc, DomainDesc(BoundedDD),
  RealInterval(..), Space, Literal)
import Language.Drasil.Expr.Development (ArithBinOp, AssocArithOper,
  AssocBoolOper, AssocConcatOper, Completeness, ESBBinOp, ESSBinOp, EqBinOp,
  LABinOp, NVVBinOp, OrdBinOp, UFunc, UFuncB, UFuncVN, UFuncVV, VVNBinOp,
  VVVBinOp)

import Drasil.Code.CodeExpr.Lang (CodeExprF(..))

-- | A child expression paired with the result of folding it.
type Sub a r = (CodeExprF a, r)

-- | One handler per constructor of 'CodeExpr'.
data CodeExprAlg a r = CodeExprAlg
  { onLit      :: Literal -> r
  , onAssocA   :: AssocArithOper -> [Sub a r] -> r
  , onAssocB   :: AssocBoolOper -> [Sub a r] -> r
  , onAssocC   :: AssocConcatOper -> [Sub a r] -> r
  , onC        :: a -> r
  , onFCall    :: a -> [Sub a r] -> [(a, Sub a r)] -> r
  , onNew      :: a -> [Sub a r] -> [(a, Sub a r)] -> r
  , onMessage  :: a -> a -> [Sub a r] -> [(a, Sub a r)] -> r
  , onField    :: a -> a -> r
  , onCase     :: Completeness -> [(Sub a r, Sub a r)] -> r
  , onMatrix   :: [[Sub a r]] -> r
  , onSet      :: Space -> [Sub a r] -> r
  , onVariable :: String -> Sub a r -> r
  , onUnaryOp   :: UFunc -> Sub a r -> r
  , onUnaryOpB  :: UFuncB -> Sub a r -> r
  , onUnaryOpVV :: UFuncVV -> Sub a r -> r
  , onUnaryOpVN :: UFuncVN -> Sub a r -> r
  , onArith :: ArithBinOp -> Sub a r -> Sub a r -> r
  , onEq    :: EqBinOp -> Sub a r -> Sub a r -> r
  , onLA    :: LABinOp -> Sub a r -> Sub a r -> r
  , onOrd   :: OrdBinOp -> Sub a r -> Sub a r -> r
  , onVVV   :: VVVBinOp -> Sub a r -> Sub a r -> r
  , onVVN   :: VVNBinOp -> Sub a r -> Sub a r -> r
  , onNVV   :: NVVBinOp -> Sub a r -> Sub a r -> r
  , onESS   :: ESSBinOp -> Sub a r -> Sub a r -> r
  , onESB   :: ESBBinOp -> Sub a r -> Sub a r -> r
  , onOperator :: AssocArithOper -> DiscreteDomainDesc (Sub a r) (Sub a r) -> Sub a r -> r
  , onRealI    :: a -> RealInterval (Sub a r) (Sub a r) -> r
  }

-- | Fold a 'CodeExpr' with the given handlers. The results are lazy, so a
-- handler that ignores a child's result never forces it.
paraCodeExpr :: CodeExprAlg a r -> CodeExprF a -> r
paraCodeExpr alg = go
  where
    sub e = (e, go e)
    named ns = [(n, sub e) | (n, e) <- ns]

    go (Lit l)               = onLit alg l
    go (AssocA o xs)         = onAssocA alg o (sub <$> xs)
    go (AssocB o xs)         = onAssocB alg o (sub <$> xs)
    go (AssocC o xs)         = onAssocC alg o (sub <$> xs)
    go (C c)                 = onC alg c
    go (FCall f xs ns)       = onFCall alg f (sub <$> xs) (named ns)
    go (New c xs ns)         = onNew alg c (sub <$> xs) (named ns)
    go (Message a m xs ns)   = onMessage alg a m (sub <$> xs) (named ns)
    go (Field o f)           = onField alg o f
    go (Case cm ps)          = onCase alg cm [(sub p, sub q) | (p, q) <- ps]
    go (Matrix m)            = onMatrix alg (fmap sub <$> m)
    go (Set sp xs)           = onSet alg sp (sub <$> xs)
    go (Variable s e)        = onVariable alg s (sub e)
    go (UnaryOp o e)         = onUnaryOp alg o (sub e)
    go (UnaryOpB o e)        = onUnaryOpB alg o (sub e)
    go (UnaryOpVV o e)       = onUnaryOpVV alg o (sub e)
    go (UnaryOpVN o e)       = onUnaryOpVN alg o (sub e)
    go (ArithBinaryOp o a b) = onArith alg o (sub a) (sub b)
    go (EqBinaryOp o a b)    = onEq alg o (sub a) (sub b)
    go (LABinaryOp o a b)    = onLA alg o (sub a) (sub b)
    go (OrdBinaryOp o a b)   = onOrd alg o (sub a) (sub b)
    go (VVVBinaryOp o a b)   = onVVV alg o (sub a) (sub b)
    go (VVNBinaryOp o a b)   = onVVN alg o (sub a) (sub b)
    go (NVVBinaryOp o a b)   = onNVV alg o (sub a) (sub b)
    go (ESSBinaryOp o a b)   = onESS alg o (sub a) (sub b)
    go (ESBBinaryOp o a b)   = onESB alg o (sub a) (sub b)
    go (Operator o (BoundedDD v t lo hi) body) =
      onOperator alg o (BoundedDD v t (sub lo) (sub hi)) (sub body)
    go (RealI c ri)          = onRealI alg c (subInterval ri)

    subInterval (Bounded (i, a) (j, b)) = Bounded (i, sub a) (j, sub b)
    subInterval (UpTo (i, a))           = UpTo (i, sub a)
    subInterval (UpFrom (i, b))         = UpFrom (i, sub b)
