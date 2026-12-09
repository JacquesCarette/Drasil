-- | A generic fold over 'CodeExpr'. Each case also receives the original
-- subexpression, so a handler can look at a child's shape without
-- re-matching the whole tree itself.
module Drasil.Code.CodeExpr.Fold (Sub, CodeExprAlg(..), paraCodeExpr) where

import Drasil.Code.CodeExpr.Lang (CodeExpr(..))
import Drasil.Database (UID)
import Language.Drasil (DiscreteDomainDesc, DomainDesc(BoundedDD),
  RealInterval(..), Space)
import Language.Drasil.Expr.Development (ArithBinOp, AssocArithOper,
  AssocBoolOper, AssocConcatOper, Completeness, ESBBinOp, ESSBinOp, EqBinOp,
  LABinOp, NVVBinOp, OrdBinOp, UFunc, UFuncB, UFuncVN, UFuncVV, VVNBinOp,
  VVVBinOp)
import Language.Drasil.Literal.Development (Literal)

-- | A child expression paired with the result of folding it.
type Sub r = (CodeExpr, r)

-- | One handler per constructor of 'CodeExpr'.
data CodeExprAlg r = CodeExprAlg
  { onLit      :: Literal -> r
  , onAssocA   :: AssocArithOper -> [Sub r] -> r
  , onAssocB   :: AssocBoolOper -> [Sub r] -> r
  , onAssocC   :: AssocConcatOper -> [Sub r] -> r
  , onC        :: UID -> r
  , onFCall    :: UID -> [Sub r] -> [(UID, Sub r)] -> r
  , onNew      :: UID -> [Sub r] -> [(UID, Sub r)] -> r
  , onMessage  :: UID -> UID -> [Sub r] -> [(UID, Sub r)] -> r
  , onField    :: UID -> UID -> r
  , onCase     :: Completeness -> [(Sub r, Sub r)] -> r
  , onMatrix   :: [[Sub r]] -> r
  , onSet      :: Space -> [Sub r] -> r
  , onVariable :: String -> Sub r -> r
  , onUnaryOp   :: UFunc -> Sub r -> r
  , onUnaryOpB  :: UFuncB -> Sub r -> r
  , onUnaryOpVV :: UFuncVV -> Sub r -> r
  , onUnaryOpVN :: UFuncVN -> Sub r -> r
  , onArith :: ArithBinOp -> Sub r -> Sub r -> r
  , onEq    :: EqBinOp -> Sub r -> Sub r -> r
  , onLA    :: LABinOp -> Sub r -> Sub r -> r
  , onOrd   :: OrdBinOp -> Sub r -> Sub r -> r
  , onVVV   :: VVVBinOp -> Sub r -> Sub r -> r
  , onVVN   :: VVNBinOp -> Sub r -> Sub r -> r
  , onNVV   :: NVVBinOp -> Sub r -> Sub r -> r
  , onESS   :: ESSBinOp -> Sub r -> Sub r -> r
  , onESB   :: ESBBinOp -> Sub r -> Sub r -> r
  , onOperator :: AssocArithOper -> DiscreteDomainDesc (Sub r) (Sub r) -> Sub r -> r
  , onRealI    :: UID -> RealInterval (Sub r) (Sub r) -> r
  }

-- | Fold a 'CodeExpr' with the given handlers. The results are lazy, so a
-- handler that ignores a child's result never forces it.
paraCodeExpr :: CodeExprAlg r -> CodeExpr -> r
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
