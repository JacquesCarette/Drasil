module Drasil.Code.CodeExpr.Extract (
    eDep, eDep',
    eNamesRI
) where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)

import Drasil.Database (UID)

import Drasil.Code.CodeExpr.Lang (CodeExpr, eNames', eNamesRI)

-- | Get dependencies from an equation.
eDep :: CodeExpr -> [UID]
eDep = nubOrd . toList

-- | Get dependencies from an equation, without functions.
eDep' :: CodeExpr -> [UID]
eDep' = nubOrd . eNames'
