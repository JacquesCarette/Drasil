module Language.Drasil.Expr.Literal.Class (LiteralC(..)) where

class LiteralC r where
    int      :: Integer -> r
    str      :: String -> r
    dbl      :: Double -> r
    exactDbl :: Integer -> r
    perc     :: Integer -> Integer -> r
