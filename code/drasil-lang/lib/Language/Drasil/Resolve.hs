-- | Defines functions for resolving UIDs to other types
module Language.Drasil.Resolve (toSymbol) where

import Drasil.Database (ChunkDB)

import Language.Drasil.Expr.Lang (Expr, ExprF)
import Language.Drasil.Nugget.Stages (Stage)
import Language.Drasil.Nugget.Symbol (Symbol)
import Language.Drasil.Printing.ExprCommon (lookupC)

toSymbol :: Stage -> ChunkDB -> Expr -> ExprF Symbol
toSymbol s c = fmap (lookupC s c)

