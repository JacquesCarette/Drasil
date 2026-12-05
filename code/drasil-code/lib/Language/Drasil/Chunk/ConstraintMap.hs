module Language.Drasil.Chunk.ConstraintMap (ConstraintCEMap, ConstraintCE,
  constraintMap, physLookup, sfwrLookup
) where

import Control.Lens ((^.))
import qualified Data.Map as Map

import Drasil.Database (UID, HasUID(..))
import Language.Drasil (Constraint, Constrained(..), isPhysC, isSfwrC)

import Drasil.Code.CodeExpr.Convert (constraint)
import Drasil.Code.CodeExpr.Lang (CodeExpr)

-- | Type synonym for 'Constraint CodeExpr'
type ConstraintCE = Constraint CodeExpr

-- | Constraints map. Contains all 'Constraint's.
type ConstraintCEMap = Map.Map UID [ConstraintCE]

-- | Creates a map from 'UID' to 'Constraint's for constrained chunks.
constraintMap :: (HasUID c, Constrained c) => [c] -> ConstraintCEMap
constraintMap = Map.fromList . fmap (\x -> (x ^. uid, constraint <$> x ^. constraints))

-- | Returns a pair of a chunk and its physical constraints.
physLookup :: HasUID q => ConstraintCEMap -> q -> (q, [ConstraintCE])
physLookup m q = constraintLookup q m (filter isPhysC)

-- | Returns a pair of a chunk and its software constraints.
sfwrLookup :: HasUID q => ConstraintCEMap -> q -> (q, [ConstraintCE])
sfwrLookup m q = constraintLookup q m (filter isSfwrC)

-- | Returns a chunk and a filtered list of its constraints.
constraintLookup :: HasUID q => q -> ConstraintCEMap
                      -> ([ConstraintCE] -> [ConstraintCE]) -> (q, [ConstraintCE])
constraintLookup q m filt = (q, foldMap filt (Map.lookup (q ^. uid) m))
