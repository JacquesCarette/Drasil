module Language.Drasil.Expr.Literal (Literal(..)) where

import Drasil.Database (HasChunkRefs(..))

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
