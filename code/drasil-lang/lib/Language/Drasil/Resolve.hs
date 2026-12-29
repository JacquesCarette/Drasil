-- | Defines functions for resolving UIDs to other types
module Language.Drasil.Resolve (toSymbol) where

import Drasil.Database (ChunkDB, UID)

import Language.Drasil.Nugget.Stages (Stage)
import Language.Drasil.Nugget.Symbol (Symbol)
import Language.Drasil.Layout.ExprCommon (lookupC)

-- | Resolves every UID in a structure to its symbol at the given stage.
toSymbol :: Functor f => ChunkDB -> Stage -> f UID -> f Symbol
toSymbol c s = fmap (lookupC c s)
