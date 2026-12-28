-- | Defines functions to render 'CodeExpr's as printable 'P.Expr's.
module Language.Drasil.Printing.ModelExpr (modelExpr, modelExpr') where

import Control.Lens ((^.))
import Data.List (intersperse)

import Language.Drasil.Expr.Lang (UFunc(..), UFuncB(..), UFuncVV(..), UFuncVN(..)
  , ArithBinOp(..), EqBinOp(..), LABinOp(..), OrdBinOp(..)
  , VVVBinOp(..), VVNBinOp(..), NVVBinOp(..), ESSBinOp(..), ESBBinOp(..)
  , AssocArithOper(..), Completeness)
import Language.Drasil.Expr.Precedence (precA, precC)
import Language.Drasil.Expr.Literal.Class (LiteralC(int))
import Language.Drasil.Expr.Literal (Literal(..))
import Language.Drasil.Nugget.Domains (DomainDesc(..), RTopology(..))
import Language.Drasil.Nugget.Intervals (RealInterval(..), Inclusive(..))
import qualified Language.Drasil.Nugget.Symbol as S (Symbol(..))
import Language.Drasil.ModelExpr.Fold (ModelExprAlg(..), Sub, paraModelExpr)
import Language.Drasil.ModelExpr.Lang (ModelExpr, ModelExprF(..), SpaceBinOp(..),
  StatBinOp(..), AssocBoolOper(..), DerivType(..))
import Language.Drasil.ModelExpr.Precedence (mePrec, precB)
import qualified Language.Drasil.Resolve as Resolve

import qualified Drasil.Document.Layout.Internal as P

import Language.Drasil.Printing.PrintingInformation (PrintingInformation, notation, stg, sysdb)
import Language.Drasil.Printing.Literal (literal)
import Language.Drasil.Printing.Space (space)
import Language.Drasil.Printing.Symbol (symbol)

-- | A child expression with its already printed form.
type PSub = Sub S.Symbol P.Expr

-- | Helper that adds parenthesis to a display expression where appropriate.
modelExpr' :: PrintingInformation -> Int -> ModelExpr -> P.Expr
modelExpr' s p e = fence p (e, modelExpr e s)

-- | Translate Exprs to printable layout AST.
modelExpr :: ModelExpr -> PrintingInformation -> P.Expr
modelExpr e sm = paraModelExpr (modelExprAlg sm) $
  Resolve.toSymbol (sm ^. stg) (sm ^. sysdb) e

-- | One handler per kind of expression.
modelExprAlg :: PrintingInformation -> ModelExprAlg S.Symbol P.Expr
modelExprAlg sm = ModelExprAlg
  { onLit       = \l -> literal l (sm ^. notation)
  , onSpc       = space
  , onAssocA    = assocArith sm
  , onAssocB    = \o -> assoc (boolOp o) (precB o)
  , onAssocC    = assoc P.SUnion . precC
  , onDeriv     = deriv
  , onC         = symbol
  , onFCall     = call
  , onCase      = caseRow
  , onMatrix    = \m -> P.Mtx (fmap snd <$> m)
  , onSet       = \_ xs -> P.Fenced P.Curly P.Curly $ P.Row $
      intersperse (P.MO P.Comma) $ fence (precB And) <$> xs
  , onVariable  = \_ inner -> snd inner
  , onUnaryOp   = unary
  , onUnaryOpB  = \Not u -> P.Row [P.MO P.Not, snd u]
  , onUnaryOpVV = \NegV u -> neg u
  , onUnaryOpVN = unaryVN
  , onArith     = arith
  , onEq        = \o a b -> case o of
      Eq  -> bop P.Eq a b
      NEq -> bop P.NEq a b
  , onLA        = \_ a b -> indx a b
  , onOrd       = \o a b -> case o of
      Lt  -> bop P.Lt a b
      Gt  -> bop P.Gt a b
      LEq -> bop P.LEq a b
      GEq -> bop P.GEq a b
  , onSpace     = \IsIn l r -> P.Row [snd l, P.MO P.IsIn, snd r]
  , onStat      = \Defines l r -> P.Row [snd l, P.MO P.Eq, snd r]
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
  , onRealI     = renderRealInt
  , onForAll    = \c s de -> P.Row [
      P.MO P.ForAll, symbol c, P.MO P.IsIn, space s,
      P.MO P.Dot, snd de
    ]
  }

boolOp :: AssocBoolOper -> P.Ops
boolOp And         = P.And
boolOp Or          = P.Or
boolOp Equivalence = P.Eq

-- | Wrap a printed child in parentheses when its precedence is below the given one.
fence :: Int -> Sub a P.Expr -> P.Expr
fence p (e, r) = if mePrec e < p then P.parens r else r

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
  Add -> P.Row $ addRow (precA o) xs
  Mul -> P.Row $ mulRow sm (precA o) xs

-- | Add the plus sign only when the next term is not a 'Neg' negation.
addRow :: Int -> [PSub] -> [P.Expr]
addRow _ []  = []
addRow p [x] = [fence p x]
addRow p (x : rest@((UnaryOp Neg _, _) : _)) = fence p x : addRow p rest
addRow p (x : rest) = fence p x : P.MO P.Add : addRow p rest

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
mulRow sm p [] = [fence p (one, modelExpr one sm)]
  where one = int 1 :: ModelExpr

-- | For printing expressions that call something.
call :: S.Symbol -> [PSub] -> P.Expr
call f [x] = P.Row [symbol f, P.parens $ snd x]
call f ps  = P.Row [symbol f,
  P.parens $ P.Row $ intersperse (P.MO P.Comma) (snd <$> ps)]

caseRow :: Completeness -> [(PSub, PSub)] -> P.Expr
caseRow _ ps
  | length ps < 2 = error "Attempting to use multi-case modelExpr incorrectly"
  | otherwise     = P.Case [(snd c, snd v) | (c, v) <- ps]

-- | Helper function for display nth derivative
sup :: Integer -> [P.Expr]
sup n | n == 1 = []
      | n > 1 = [P.Sup (P.Int n)]
      | otherwise = error "non-positive argument to derivative"

-- | Render a derivative of the given order and kind.
deriv :: Integer -> DerivType -> PSub -> S.Symbol -> P.Expr
deriv 0 _ a _ = P.Row [snd a]
deriv n t a b =
  P.Div (P.Row (st <> sup n <> [snd a]))
    (P.Row (st <> [symbol b] <> sup n))
  where
    st = case t of
      Part  -> [P.Spc P.Thin, P.MO P.Partial]
      Total -> [P.Spc P.Thin, P.Ident "d"]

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
unary MakeRef _ = error "modelExpr: UnaryOp MakeRef not implemented"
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
neg' :: ModelExprF a -> Bool
neg' (Lit (Dbl _))          = True
neg' (Lit (Int _))          = True
neg' (Lit (ExactDbl _))     = True
neg' Operator{}             = True
neg' (AssocA Mul _)       = True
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
indx :: PSub -> PSub -> P.Expr
indx (C c, _) i = f c
  where
    i' = snd i
    f (S.Corners [] [] [] [b] e) =
      P.Row [P.Row [symbol e, P.Sub (P.Row [symbol b, P.MO P.Comma, i'])]] -- FIXME, extra Row
    f a@(S.Variable _) = P.Row [symbol a, P.Sub i']
    f a@(S.Label _)    = P.Row [symbol a, P.Sub i']
    f e                = P.Row [P.Row [symbol e], P.Sub i']
indx a i = P.Row [P.Row [snd a], P.Sub (snd i)]

-- | Big operators (sum, integral, product), over a bounded or an unbounded domain.
bigOp :: AssocArithOper -> DomainDesc t PSub PSub -> PSub -> P.Expr
bigOp Add (BoundedDD v Continuous l h) e =
  P.Row [P.MO P.Inte, P.Sub (snd l), P.Sup (snd h),
         P.Row [snd e], P.Spc P.Thin, P.Ident "d", symbol v]
bigOp Add (AllDD v Continuous) e =
  P.Row [P.MO P.Inte, P.Sub (symbol v), P.Row [snd e], P.Spc P.Thin,
         P.Ident "d", symbol v]
bigOp Add (BoundedDD v Discrete l h) e =
  P.Row [P.MO P.Summ, P.Sub (P.Row [symbol v, P.MO P.Eq, snd l]), P.Sup (snd h),
         P.Row [snd e]]
bigOp Add (AllDD _ Discrete) e = P.Row [P.MO P.Summ, P.Row [snd e]]
bigOp Mul (BoundedDD v Discrete l h) e =
  P.Row [P.MO P.Prod, P.Sub (P.Row [symbol v, P.MO P.Eq, snd l]), P.Sup (snd h),
         P.Row [snd e]]
bigOp Mul (AllDD _ Discrete) e = P.Row [P.MO P.Prod, P.Row [snd e]]
bigOp Mul (AllDD _ Continuous) _ = error "Printing/Import.hs Product-Integral not implemented."
bigOp Mul (BoundedDD _ Continuous _ _) _ = error "Printing/Import.hs Product-Integral not implemented."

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
