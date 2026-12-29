-- | Defines functions for printing symbols.
module Language.Drasil.Printing.Symbol (symbol, symbol') where

import Language.Drasil.ShortHands (cDelta)
import Language.Drasil.Nugget.Symbol (Decoration(..), Symbol(..))
import qualified Drasil.Document.Layout.Internal as P

-- | Converts a symbol into an expression.
symbol :: Symbol -> P.Expr
symbol (Variable s) = P.Ident s
symbol (Label    s) = P.Label s
symbol (Integ    n) = P.Int (toInteger n)
symbol Circle       = P.Spec P.Circle
--symbol (Greek g)    = P.Gr g
symbol (Concat  sl) = P.Row $ symbol <$> sl
--
-- Handle the special cases first, then general case
symbol (Corners [] [] [x] [] s) = P.Row [P.Row [symbol s, P.Sup $ symbol x]]
symbol (Corners [] [] [] [x] s) = P.Row [P.Row [symbol s, P.Sub $ symbol x]]
symbol (Corners [_] [] [] [] _) = error "rendering of ul prescript"
symbol (Corners [] [_] [] [] _) = error "rendering of ll prescript"
symbol Corners{}                = error "rendering of Corners (general)"
symbol (Atop f s)               = sFormat f s
symbol Empty                    = P.Row []

-- | Helper that adds decoration to symbols (for vectors, derivatives, etc.).
sFormat :: Decoration -> Symbol -> P.Expr
sFormat Hat        s = P.Over P.Hat $ symbol s
sFormat Vector     s = P.Font P.Bold $ symbol s
sFormat Prime      s = P.Row [symbol s, P.MO P.Prime]
sFormat Delta      s = P.Row [symbol cDelta, symbol s]
sFormat Magnitude  s = P.Fenced P.Norm P.Norm $ symbol s

-- | A Specialized version for dealing with indices
symbol' :: Symbol -> P.Expr -> P.Expr
symbol' (Corners [] [] [] [b] e) i =
      P.Row [P.Row [symbol e, P.Sub (P.Row [symbol b, P.MO P.Comma, i])]] -- FIXME, extra Row
symbol' a@(Variable _) i = P.Row [symbol a, P.Sub i]
symbol' a@(Label _)    i = P.Row [symbol a, P.Sub i]
symbol' e              i = P.Row [P.Row [symbol e], P.Sub i]

