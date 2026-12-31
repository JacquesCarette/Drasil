-- | Defines functions to find Chunk UIDs within 'ModelExpr's.
module Language.Drasil.ModelExpr.Extract (meDep) where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)

import Drasil.Database (UID)

import Language.Drasil.ModelExpr.Lang (ModelExpr)

-- | Get dependencies from an equation.
meDep :: ModelExpr -> [UID]
meDep = nubOrd . toList
