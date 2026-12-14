-- | Defines functions for printing units.
module Language.Drasil.Printing.Units (symbol, pUnit) where

import Data.Bifunctor (second)
import Data.List (partition)

import Language.Drasil.Nugget.Symbol (Symbol(..))
import Language.Drasil.UnitLang (USymb(..))
import Language.Drasil.Printing.Symbol (symbol)
import qualified Drasil.Document.Layout.Internal as P

-- | Renders a unit symbol as a printable expression.
pUnit :: USymb -> P.Expr
pUnit (US ls) = formatu t b
  where
    (t, b) = partition ((> 0) . snd) ls
    formatu :: [(Symbol, Integer)] -> [(Symbol, Integer)] -> P.Expr
    formatu [] l = line l
    formatu l [] = P.Row $ powu <$> l
    formatu nu de = P.Div (line nu) $ line $ second negate <$> de
    line :: [(Symbol, Integer)] -> P.Expr
    line []  = P.Row [] -- should not happen ?
    line [n] = powu n
    line l   = P.Row $ powu <$> l
    powu :: (Symbol, Integer) -> P.Expr
    powu (n, 1) = symbol n
    powu (n, p) = P.Row [symbol n, P.Sup $ P.Int p]
