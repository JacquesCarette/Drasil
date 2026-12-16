-- | A generic fold over 'ModelExpr'. Each case also receives the original
-- subexpression, so a handler can look at a child's shape without
-- re-matching the whole tree itself.
module Language.Drasil.ModelExpr.Fold (Sub, ModelExprAlg(..), paraModelExpr) where

import Data.Bifunctor (bimap)

import Drasil.Database (UID)
import Language.Drasil.Expr.Lang (ArithBinOp, AssocArithOper, AssocConcatOper,
  Completeness, ESBBinOp, ESSBinOp, EqBinOp, LABinOp, NVVBinOp, OrdBinOp,
  UFunc, UFuncB, UFuncVN, UFuncVV, VVNBinOp, VVVBinOp)
import Language.Drasil.Expr.Literal (Literal)
import Language.Drasil.ModelExpr.Lang (ModelExpr, ModelExprF(..), AssocBoolOper, DerivType,
  SpaceBinOp, StatBinOp)
import Language.Drasil.Domains (DomainDesc)
import Language.Drasil.Intervals (RealInterval(..))
import Language.Drasil.Nugget.Space (Space)

-- | A child expression paired with the result of folding it.
type Sub r = (ModelExpr, r)

-- | One handler per constructor of 'ModelExpr'.
data ModelExprAlg r = ModelExprAlg
  { onLit       :: Literal -> r
  , onSpc       :: Space -> r
  , onAssocA    :: AssocArithOper -> [Sub r] -> r
  , onAssocB    :: AssocBoolOper -> [Sub r] -> r
  , onAssocC    :: AssocConcatOper -> [Sub r] -> r
  , onDeriv     :: Integer -> DerivType -> Sub r -> UID -> r
  , onC         :: UID -> r
  , onFCall     :: UID -> [Sub r] -> r
  , onCase      :: Completeness -> [(Sub r, Sub r)] -> r
  , onMatrix    :: [[Sub r]] -> r
  , onSet       :: Space -> [Sub r] -> r
  , onVariable  :: String -> Sub r -> r
  , onUnaryOp   :: UFunc -> Sub r -> r
  , onUnaryOpB  :: UFuncB -> Sub r -> r
  , onUnaryOpVV :: UFuncVV -> Sub r -> r
  , onUnaryOpVN :: UFuncVN -> Sub r -> r
  , onArith :: ArithBinOp -> Sub r -> Sub r -> r
  , onEq    :: EqBinOp -> Sub r -> Sub r -> r
  , onLA    :: LABinOp -> Sub r -> Sub r -> r
  , onOrd   :: OrdBinOp -> Sub r -> Sub r -> r
  , onSpace :: SpaceBinOp -> Sub r -> Sub r -> r
  , onStat  :: StatBinOp -> Sub r -> Sub r -> r
  , onVVV   :: VVVBinOp -> Sub r -> Sub r -> r
  , onVVN   :: VVNBinOp -> Sub r -> Sub r -> r
  , onNVV   :: NVVBinOp -> Sub r -> Sub r -> r
  , onESS   :: ESSBinOp -> Sub r -> Sub r -> r
  , onESB   :: ESBBinOp -> Sub r -> Sub r -> r
    -- | 'Operator' can hold any 'DomainDesc' (bounded or not), so this
    -- handler must work for every topology index.
  , onOperator :: forall t. AssocArithOper -> DomainDesc t (Sub r) (Sub r) -> Sub r -> r
  , onRealI    :: UID -> RealInterval (Sub r) (Sub r) -> r
  , onForAll   :: UID -> Space -> Sub r -> r
  }

-- | Fold a 'ModelExpr' with the given handlers. The results are lazy, so a
-- handler that ignores a child's result never forces it.
paraModelExpr :: ModelExprAlg r -> ModelExpr -> r
paraModelExpr alg = go
  where
    sub e = (e, go e)

    go (Lit l)               = onLit alg l
    go (Spc s)               = onSpc alg s
    go (AssocA o xs)         = onAssocA alg o (sub <$> xs)
    go (AssocB o xs)         = onAssocB alg o (sub <$> xs)
    go (AssocC o xs)         = onAssocC alg o (sub <$> xs)
    go (Deriv n t e c)       = onDeriv alg n t (sub e) c
    go (C c)                 = onC alg c
    go (FCall f xs)          = onFCall alg f (sub <$> xs)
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
    go (SpaceBinaryOp o a b) = onSpace alg o (sub a) (sub b)
    go (StatBinaryOp o a b)  = onStat alg o (sub a) (sub b)
    go (VVVBinaryOp o a b)   = onVVV alg o (sub a) (sub b)
    go (VVNBinaryOp o a b)   = onVVN alg o (sub a) (sub b)
    go (NVVBinaryOp o a b)   = onNVV alg o (sub a) (sub b)
    go (ESSBinaryOp o a b)   = onESS alg o (sub a) (sub b)
    go (ESBBinaryOp o a b)   = onESB alg o (sub a) (sub b)
    go (Operator o dd body)  = onOperator alg o (bimap sub sub dd) (sub body)
    go (RealI c ri)          = onRealI alg c (subInterval ri)
    go (ForAll c sp e)       = onForAll alg c sp (sub e)

    subInterval (Bounded (i, a) (j, b)) = Bounded (i, sub a) (j, sub b)
    subInterval (UpTo (i, a))           = UpTo (i, sub a)
    subInterval (UpFrom (i, b))         = UpFrom (i, sub b)
