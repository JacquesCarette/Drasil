-- | Defines functions to render 'CodeExpr's as printable 'P.Expr's.
module Drasil.Code.Printers.CodeExpr (codeExpr) where

import Control.Lens ((^.))
import Data.List (intersperse)

import Drasil.Code.CodeExpr.Fold (CodeExprAlg(..), Sub, paraCodeExpr)
import Drasil.Code.CodeExpr.Lang (CodeExpr, CodeExprF(..))
import Drasil.Code.CodeExpr.Precedence (eprec, precA, precB)

import Drasil.Database (UID)
import Language.Drasil (DiscreteDomainDesc, DomainDesc(..), Inclusive(..),
  RTopology(..), RealInterval(..), LiteralC (int))
import Language.Drasil.Expr.Development (ArithBinOp(..), EqBinOp(..),
  LABinOp(..), OrdBinOp(..), VVVBinOp(..), VVNBinOp(..), NVVBinOp(..),
  ESSBinOp(..), ESBBinOp(..), AssocArithOper(..), AssocBoolOper(..),
  Completeness, UFunc(..), UFuncB(..), UFuncVV(..), UFuncVN(..))
import qualified Language.Drasil.Display as S (Symbol(..))
import Language.Drasil.Literal.Development (Literal(..))

import qualified Drasil.Document.Layout.Internal as P
import Language.Drasil.Printers (PrintingInformation, notation, lookupC',
  literal, symbol)

-- | A child expression with its already printed form.
type PSub = Sub P.Expr

-- | Translate 'CodeExpr's to printable layout AST 'Expr's.
codeExpr :: PrintingInformation -> CodeExpr -> P.Expr
codeExpr sm = paraCodeExpr (codeAlg sm)

-- | One handler per kind of expression.
codeAlg :: PrintingInformation -> CodeExprAlg P.Expr
codeAlg sm = CodeExprAlg
  { onLit       = \l -> literal l (sm ^. notation)
  , onAssocA    = assocArith sm
  , onAssocB    = \o -> assoc (boolOp o) (precB o)
  , onAssocC    = \_ xs -> P.Row $ mulRow sm (precA Mul) xs
  , onC         = symbol . lookupC' sm
  , onFCall     = \f ps ns -> case (ps, ns) of
      ([x], []) -> P.Row [symbol $ lookupC' sm f, P.parens $ snd x]
      _         -> call sm f ps ns
  , onNew       = call sm
  , onMessage   = \a m ps ns ->
      P.Row [symbol $ lookupC' sm a, P.MO P.Point, call sm m ps ns]
  , onField     = \o f ->
      P.Row [symbol $ lookupC' sm o, P.MO P.Point, symbol $ lookupC' sm f]
  , onCase      = caseRow
  , onMatrix    = \m -> P.Mtx (fmap snd <$> m)
  , onSet       = \_ xs -> P.Row (snd <$> xs)
  , onVariable  = \_ inner -> snd inner
  , onUnaryOp   = unary
  , onUnaryOpB  = \Not u -> P.Row [P.MO P.Not, snd u]
  , onUnaryOpVV = \NegV u -> neg u
  , onUnaryOpVN = unaryVN
  , onArith     = arith
  , onEq        = \o a b -> case o of
      Eq  -> bop P.Eq a b
      NEq -> bop P.NEq a b
  , onLA        = \_ a b -> indx sm a b
  , onOrd       = \o a b -> case o of
      Lt  -> bop P.Lt a b
      Gt  -> bop P.Gt a b
      LEq -> bop P.LEq a b
      GEq -> bop P.GEq a b
  , onVVV       = \o a b -> case o of
      Cross -> bop P.Cross a b
      VAdd  -> bop P.VAdd a b
      VSub  -> bop P.VSub a b
  , onVVN       = \Dot a b -> bop P.Dot a b
  , onNVV       = \Scale a b -> bop P.Scale a b
  , onESS       = \o a b -> case o of
      SAdd    -> bop P.SAdd a b
      SRemove -> bop P.SRemove a b
  , onESB       = \SContains a b -> bop P.SContains a b
  , onOperator  = bigOp
  , onRealI     = renderRealInt . lookupC' sm
  }

boolOp :: AssocBoolOper -> P.Ops
boolOp And = P.And
boolOp Or  = P.Or

-- | Wrap a printed child in parentheses when its precedence is below the given one.
fence :: Int -> PSub -> P.Expr
fence p (e, r) = if eprec e < p then P.parens r else r

-- | Binary operator row.
bop :: P.Ops -> PSub -> PSub -> P.Expr
bop o a b = P.Row [snd a, P.MO o, snd b]

-- | Operator applied to one argument in brackets.
mkCall :: P.Ops -> PSub -> P.Expr
mkCall o u = P.Row [P.MO o, P.parens (snd u)]

-- | Common method of converting associative operations into printable layout AST.
assoc :: P.Ops -> Int -> [PSub] -> P.Expr
assoc op p xs = P.Row $ intersperse (P.MO op) $ fence p <$> xs

assocArith :: PrintingInformation -> AssocArithOper -> [PSub] -> P.Expr
assocArith sm o xs = case o of
  Add -> P.Row $ addExprFilter (fence (precA o) <$> xs)
  Mul -> P.Row $ mulRow sm (precA o) xs

-- | Add add symbol only when the second Expr is not negation
addExprFilter :: [P.Expr] -> [P.Expr]
addExprFilter [] = []
addExprFilter [x] = [x]
addExprFilter (x1:P.Row[P.MO P.Neg, x2]:xs) = x1 : addExprFilter (P.Row[P.MO P.Neg, x2] : xs)
addExprFilter (x:xs) = x : P.MO P.Add : addExprFilter xs

-- | Multiplication uses a dot when the next factor is a number.
mulRow :: PrintingInformation -> Int -> [PSub] -> [P.Expr]
mulRow sm p (x:y:rest) = fence p x : P.MO sep : mulRow sm p (y : rest)
  where
    sep = case fst y of
      Lit (Int _)      -> P.Dot
      Lit (ExactDbl _) -> P.Dot
      Lit (Dbl _)      -> P.Dot
      _                -> P.Mul
mulRow _ p [x] = [fence p x]
mulRow sm p [] = [fence p (one, codeExpr sm one)]
  where one = int 1 :: CodeExpr

-- | For printing expressions that call something.
call :: PrintingInformation -> UID -> [PSub] -> [(UID, PSub)] -> P.Expr
call sm f ps ns = P.Row [symbol $ lookupC' sm f,
  P.parens $ P.Row $ intersperse (P.MO P.Comma) $ fmap snd ps <>
  zipWith (\n a -> P.Row [symbol $ lookupC' sm n,
  P.MO P.Eq, snd a]) (fst <$> ns) (snd <$> ns)]

caseRow :: Completeness -> [(PSub, PSub)] -> P.Expr
caseRow _ ps
  | length ps < 2 = error "Attempting to use multi-case codeExpr incorrectly"
  | otherwise     = P.Case [(snd c, snd v) | (c, v) <- ps]

unary :: UFunc -> PSub -> P.Expr
unary Log     u = mkCall P.Log u
unary Ln      u = mkCall P.Ln u
unary Sin     u = mkCall P.Sin u
unary Cos     u = mkCall P.Cos u
unary Tan     u = mkCall P.Tan u
unary Sec     u = mkCall P.Sec u
unary Csc     u = mkCall P.Csc u
unary Cot     u = mkCall P.Cot u
unary Arcsin  u = mkCall P.Arcsin u
unary Arccos  u = mkCall P.Arccos u
unary Arctan  u = mkCall P.Arctan u
unary MakeRef _ = error "codeExpr UnaryOp MakeRef not implemented"
unary Exp     u = P.Row [P.MO P.Exp, P.Sup $ snd u]
unary Abs     u = P.Fenced P.Abs P.Abs $ snd u
unary Sqrt    u = P.Sqrt $ snd u
unary Neg     u = neg u

unaryVN :: UFuncVN -> PSub -> P.Expr
unaryVN Norm u = P.Fenced P.Norm P.Norm $ snd u
unaryVN Dim  u = mkCall P.Dim u

arith :: ArithBinOp -> PSub -> PSub -> P.Expr
arith Frac a b = P.Div (snd a) (snd b)
arith Pow  a b = pow a b
arith Subt a b = P.Row [snd a, P.MO P.Subt, snd b]

-- | Helper for properly rendering negation of expressions.
neg' :: CodeExpr -> Bool
neg' (Lit (Dbl _))          = True
neg' (Lit (Int _))          = True
neg' (Lit (ExactDbl _))     = True
neg' Operator{}             = True
neg' (AssocA Mul _)        = True
neg' (LABinaryOp Index _ _) = True
neg' (UnaryOp _ _)          = True
neg' (UnaryOpB _ _)         = True
neg' (UnaryOpVV _ _)        = True
neg' (C _)                  = True
neg' _                      = False

-- | Render negated expressions.
neg :: PSub -> P.Expr
neg (a, ra) = P.Row [P.MO P.Neg, (if neg' a then id else P.parens) ra]

-- | Helper for properly rendering exponents.
pow :: PSub -> PSub -> P.Expr
pow (a, ra) (_, rb) = case a of
  AssocA Add _           -> inParens
  AssocA Mul _           -> inParens
  ArithBinaryOp Subt _ _ -> inParens
  ArithBinaryOp Frac _ _ -> inParens
  ArithBinaryOp Pow _ _  -> inParens
  _                      -> P.Row [ra, P.Sup rb]
  where inParens = P.Row [P.parens ra, P.Sup rb]

-- | For printing indexes.
indx :: PrintingInformation -> PSub -> PSub -> P.Expr
indx sm (C c, _) i = f s
  where
    i' = snd i
    s = lookupC' sm c
    f (S.Corners [] [] [] [b] e) =
      let e' = symbol e
          b' = symbol b in
      P.Row [P.Row [e', P.Sub (P.Row [b', P.MO P.Comma, i'])]] -- FIXME, extra Row
    f a@(S.Variable _) = P.Row [symbol a, P.Sub i']
    f a@(S.Label _)    = P.Row [symbol a, P.Sub i']
--    f a@(Greek _)  = P.Row [symbol a, P.Sub i']
    f   e          = let e' = symbol e in P.Row [P.Row [e'], P.Sub i']
indx _ a i = P.Row [P.Row [snd a], P.Sub (snd i)]

-- | Big operators (sum, integral, product) over a bounded domain.
bigOp :: AssocArithOper -> DiscreteDomainDesc PSub PSub -> PSub -> P.Expr
bigOp Add (BoundedDD v Continuous l h) e =
  P.Row [P.MO P.Inte, P.Sub (snd l), P.Sup (snd h),
         P.Row [snd e], P.Spc P.Thin, P.Ident "d", symbol v]
bigOp Add (BoundedDD v Discrete l h) e =
  P.Row [P.MO P.Summ, P.Sub (P.Row [symbol v, P.MO P.Eq, snd l]), P.Sup (snd h),
         P.Row [snd e]]
bigOp Mul (BoundedDD v Discrete l h) e =
  P.Row [P.MO P.Prod, P.Sub (P.Row [symbol v, P.MO P.Eq, snd l]), P.Sup (snd h),
         P.Row [snd e]]
bigOp Mul (BoundedDD _ Continuous _ _) _ =
  error "Printing/Import.hs Product-Integral not implemented."

-- | Print a 'RealInterval'.
renderRealInt :: S.Symbol -> RealInterval PSub PSub -> P.Expr
renderRealInt s (Bounded (Inc,a) (Inc,b)) =
  P.Row [snd a, P.MO P.LEq, symbol s, P.MO P.LEq, snd b]
renderRealInt s (Bounded (Inc,a) (Exc,b)) =
  P.Row [snd a, P.MO P.LEq, symbol s, P.MO P.Lt, snd b]
renderRealInt s (Bounded (Exc,a) (Inc,b)) =
  P.Row [snd a, P.MO P.Lt, symbol s, P.MO P.LEq, snd b]
renderRealInt s (Bounded (Exc,a) (Exc,b)) =
  P.Row [snd a, P.MO P.Lt, symbol s, P.MO P.Lt, snd b]
renderRealInt s (UpTo (Inc,a))   = P.Row [symbol s, P.MO P.LEq, snd a]
renderRealInt s (UpTo (Exc,a))   = P.Row [symbol s, P.MO P.Lt,  snd a]
renderRealInt s (UpFrom (Inc,a)) = P.Row [symbol s, P.MO P.GEq, snd a]
renderRealInt s (UpFrom (Exc,a)) = P.Row [symbol s, P.MO P.Gt,  snd a]
