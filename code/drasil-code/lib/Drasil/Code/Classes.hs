module Drasil.Code.Classes (
  -- * Classes
  IsArgumentName,
  Callable
) where

import Language.Drasil (HasSymbol, Stage)

-- | Some chunks can be called like functions.
class HasSymbol c Stage => Callable c

-- | Members must have a named argument.
class HasSymbol c Stage => IsArgumentName c where
