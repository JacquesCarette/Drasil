-- | A generic fold over 'ModelExpr'. Each case also receives the original
-- subexpression, so a handler can look at a child's shape without
-- re-matching the whole tree itself.
module Language.Drasil.ModelExpr.Fold (Sub, ModelExprAlg(..), paraModelExpr) where

import Data.Bifunctor (bimap)

import Language.Drasil.Expr.Lang (ArithBinOp, AssocArithOper, AssocConcatOper,
  Completeness, ESBBinOp, ESSBinOp, EqBinOp, LABinOp, NVVBinOp, OrdBinOp,
  UFunc, UFuncB, UFuncVN, UFuncVV, VVNBinOp, VVVBinOp)
import Language.Drasil.Expr.Literal (Literal)
import Language.Drasil.ModelExpr.Lang (ModelExprF(..), AssocBoolOper, DerivType,
  SpaceBinOp, StatBinOp)
import Language.Drasil.Nugget.Domains (DomainDesc)
import Language.Drasil.Nugget.Intervals (RealInterval(..))
import Language.Drasil.Nugget.Space (Space)

-- | A child expression paired with the result of folding it.
type Sub a r = (ModelExprF a, r)

-- | One handler per constructor of 'ModelExpr'.
data ModelExprAlg a r = ModelExprAlg
  { onLit       :: Literal -> r
  , onSpc       :: Space -> r
  , onAssocA    :: AssocArithOper -> [Sub a r] -> r
  , onAssocB    :: AssocBoolOper -> [Sub a r] -> r
  , onAssocC    :: AssocConcatOper -> [Sub a r] -> r
  , onDeriv     :: Integer -> DerivType -> Sub a r -> a -> r
  , onC         :: a -> r
  , onFCall     :: a -> [Sub a r] -> r
  , onCase      :: Completeness -> [(Sub a r, Sub a r)] -> r
  , onMatrix    :: [[Sub a r]] -> r
  , onSet       :: Space -> [Sub a r] -> r
  , onVariable  :: String -> Sub a r -> r
  , onUnaryOp   :: UFunc -> Sub a r -> r
  , onUnaryOpB  :: UFuncB -> Sub a r -> r
  , onUnaryOpVV :: UFuncVV -> Sub a r -> r
  , onUnaryOpVN :: UFuncVN -> Sub a r -> r
  , onArith :: ArithBinOp -> Sub a r -> Sub a r -> r
  , onEq    :: EqBinOp -> Sub a r -> Sub a r -> r
  , onLA    :: LABinOp -> Sub a r -> Sub a r -> r
  , onOrd   :: OrdBinOp -> Sub a r -> Sub a r -> r
  , onSpace :: SpaceBinOp -> Sub a r -> Sub a r -> r
  , onStat  :: StatBinOp -> Sub a r -> Sub a r -> r
  , onVVV   :: VVVBinOp -> Sub a r -> Sub a r -> r
  , onVVN   :: VVNBinOp -> Sub a r -> Sub a r -> r
  , onNVV   :: NVVBinOp -> Sub a r -> Sub a r -> r
  , onESS   :: ESSBinOp -> Sub a r -> Sub a r -> r
  , onESB   :: ESBBinOp -> Sub a r -> Sub a r -> r
    -- | 'Operator' can hold any 'DomainDesc' (bounded or not), so this
    -- handler must work for every topology index.
  , onOperator :: forall t. AssocArithOper -> DomainDesc t (Sub a r) (Sub a r) -> Sub a r -> r
  , onRealI    :: a -> RealInterval (Sub a r) (Sub a r) -> r
  , onForAll   :: a -> Space -> Sub a r -> r
  }

-- | Fold a 'ModelExpr' with the given handlers. The results are lazy, so a
-- handler that ignores a child's result never forces it.
paraModelExpr :: ModelExprAlg a r -> ModelExprF a -> r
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
