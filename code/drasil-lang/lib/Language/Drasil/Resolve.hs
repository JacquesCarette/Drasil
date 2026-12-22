-- | Defines functions for resolving UIDs to other types
module Language.Drasil.Resolve (toSymbol, toSymbolFor) where

import Control.Lens ((^.))
import Drasil.Database (ChunkDB, UID)

import Language.Drasil.Nugget.Stages (Stage)
import Language.Drasil.Nugget.Symbol (Symbol)
import Language.Drasil.Printing.ExprCommon (lookupC)
import Language.Drasil.Printing.PrintingInformation (PrintingInformation, stg, sysdb)

-- | Resolves every UID in a structure to its symbol at the given stage.
toSymbol :: Functor f => Stage -> ChunkDB -> f UID -> f Symbol
toSymbol s c = fmap (lookupC s c)

-- | Resolves every UID in a structure to its symbol, using the stage and
-- chunk database held in the 'PrintingInformation'.
toSymbolFor :: Functor f => PrintingInformation -> f UID -> f Symbol
toSymbolFor pinfo = toSymbol (pinfo ^. stg) (pinfo ^. sysdb)
