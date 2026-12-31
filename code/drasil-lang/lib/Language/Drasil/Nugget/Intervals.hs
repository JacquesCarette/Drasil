-- | Interval-related types
module Language.Drasil.Nugget.Intervals (
  -- * Types
  RealInterval(..), Inclusive(..),
) where

import           Data.Traversable          (fmapDefault, foldMapDefault)
import           Data.Bifoldable           (Bifoldable(..))
import           Data.Bifunctor            (Bifunctor(..))
import           Data.Bitraversable        (Bitraversable(..), bimapDefault, bifoldMapDefault)
import           Drasil.Database           (HasChunkRefs(..))
import qualified Data.Set                  as S (union)

-- | Inclusive or exclusive bounds.
data Inclusive = Inc | Exc

-- | A RealInterval is a subset of 'Real' (as a 'Space').
-- These come in different flavours.
-- For now, we embed 'Expr' for the bounds, but that will change as well.
data RealInterval a b where
  Bounded :: (Inclusive, a) -> (Inclusive, b) -> RealInterval a b -- ^ Interval from (x .. y).
  UpTo    :: (Inclusive, a) -> RealInterval a b                   -- ^ Interval from (-infinity .. x).
  UpFrom  :: (Inclusive, b) -> RealInterval a b                   -- ^ Interval from (x .. infinity).

-- | An interval refers to whatever its bounds refer to. Whether a bound is
-- inclusive or exclusive is only a marker, not a reference.
instance (HasChunkRefs a, HasChunkRefs b) => HasChunkRefs (RealInterval a b) where
  chunkRefs (Bounded (_, lo) (_, hi)) = chunkRefs lo `S.union` chunkRefs hi
  chunkRefs (UpTo (_, hi))            = chunkRefs hi
  chunkRefs (UpFrom (_, lo))          = chunkRefs lo
  {-# INLINABLE chunkRefs #-}

-- | One-sided view: map, fold or traverse only the upper side (the second
-- type argument). The lower side is left alone.
instance Functor (RealInterval a) where
  fmap = fmapDefault

instance Foldable (RealInterval a) where
  foldMap = foldMapDefault

instance Traversable (RealInterval a) where
  traverse = bitraverse pure

-- | A 'RealInterval' holds one thing on its lower side and one on its upper
-- side. These instances let us map over, fold, or traverse both sides.
instance Bifunctor RealInterval where
  bimap = bimapDefault

instance Bifoldable RealInterval where
  bifoldMap = bifoldMapDefault

instance Bitraversable RealInterval where
  bitraverse onLo onHi (Bounded (incL, lo) (incH, hi)) =
    Bounded <$> fmap (incL,) (onLo lo) <*> fmap (incH,) (onHi hi)
  bitraverse onLo _ (UpTo (inc, lo)) = UpTo . (,) inc <$> onLo lo
  bitraverse _ onHi (UpFrom (inc, hi)) = UpFrom . (,) inc <$> onHi hi
