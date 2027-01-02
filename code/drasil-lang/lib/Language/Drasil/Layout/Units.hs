-- | Defines functions for printing units.
module Language.Drasil.Layout.Units (pUnit, unitLayout, unitLayoutDash) where

import Data.Bifunctor (second)
import Data.List (partition)

import qualified Drasil.Document.Layout.Internal as P
import Language.Drasil.Chunk.UnitDefn (MayHaveUnit(getUnit))
import Language.Drasil.Classes (HasUnitSymbol(usymb))
import Language.Drasil.Nugget.Symbol (Symbol(..))
import Language.Drasil.UnitLang (USymb(..))
import Language.Drasil.Layout.Symbol (symbol)
import Language.Drasil.Sentence (Sentence(Sy))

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

-- | Get the units, if they exist, and wrap them as a 'Sentence'. Default value is \"--\".
unitLayoutDash :: (MayHaveUnit u) => u -> Sentence
unitLayoutDash x = maybe "--" (Sy . usymb) (getUnit x)

-- | Similar to above, except default value is \"Unitless\".
unitLayout :: (MayHaveUnit u) => u -> Sentence
unitLayout x = maybe "Unitless" (Sy . usymb) (getUnit x)
