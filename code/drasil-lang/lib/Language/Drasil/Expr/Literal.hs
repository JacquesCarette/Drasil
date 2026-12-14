module Language.Drasil.Expr.Literal (Literal(..)) where

import Drasil.Database (HasChunkRefs(..))
import Language.Drasil.Expr.Literal.Class (LiteralC(int,str,dbl,exactDbl,perc))

data Literal where
    Int      :: Integer -> Literal
    Str      :: String -> Literal
    Dbl      :: Double -> Literal
    ExactDbl :: Integer -> Literal
    Perc     :: Integer -> Integer -> Literal
    deriving Eq

-- | A 'Literal' is a constant value, so it never refers to any chunk.
instance HasChunkRefs Literal where
  chunkRefs _ = mempty
  {-# INLINABLE chunkRefs #-}

instance LiteralC Literal where
    int = Int
    str = Str
    dbl = Dbl
    exactDbl = ExactDbl
    perc = Perc
