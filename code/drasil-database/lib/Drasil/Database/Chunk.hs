{-# LANGUAGE ExistentialQuantification,
             ConstraintKinds,
             InstanceSigs,
             TypeOperators,
             TypeApplications,
             FlexibleContexts,
             UndecidableInstances,
             FlexibleInstances #-}
module Drasil.Database.Chunk (
  Chunk,
  IsChunk,
  HasChunkRefs(..),
  mkChunk, -- FIXME: mkChunk should not be exported but is temporarily because this module is NOT in `drasil-database`
  unChunk,
  chunkType
) where

import Control.Lens ((^.), to, Getter)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Set as S
import Data.Typeable (Proxy (Proxy), TypeRep, Typeable, cast, typeOf, typeRep)

import Drasil.Database.UID (HasUID (..), UID)

-- | Constraint for anything that may be considered a valid chunk type.
type IsChunk a = (HasUID a, HasChunkRefs a)

-- | A piece of reusable knowledge, with an internal identifier ('UID'),
-- possibly dependant on other chunks.
data Chunk = forall a. IsChunk a => Chunk a

instance Eq Chunk where
  (==) :: Chunk -> Chunk -> Bool
  l == r = l ^. uid == r ^. uid

instance HasUID Chunk where
  uid :: Getter Chunk UID
  uid = to (\(Chunk c) -> c ^. uid)

instance HasChunkRefs Chunk where
  chunkRefs :: Chunk -> S.Set UID
  chunkRefs (Chunk c) = chunkRefs c

-- | Create a 'Chunk', ensuring that 'Chunk's are never placed within 'Chunk's.
mkChunk :: IsChunk a => a -> Chunk
mkChunk a
  | typeOf a == typeRep (Proxy @Chunk) = error "Cannot place a Chunk inside of a Chunk"
  | otherwise = Chunk a

-- | "Open" chunks, casting them to a specific type.
unChunk :: Typeable a => Chunk -> Maybe a
unChunk (Chunk c) = cast c

-- | Ask a 'Chunk' for the type of data it codifies.
chunkType :: Chunk -> TypeRep
chunkType (Chunk c) = typeOf c

-- | The majority of chunks will relate other chunks in some way. In other
-- words, the majority of our chunks *depend* on others. 'HasChunkRefs' is meant
-- as a way to capture what things a chunk *directly* refers to (i.e., depends
-- on directly).
--
-- 'Typeable' is a superclass because every chunk must be 'Typeable' to be
-- stored in the 'ChunkDB'. Having it here means a parameterized chunk (e.g.,
-- @QDefinition e@) only ever needs @HasChunkRefs e@, never @Typeable e@.
class Typeable a => HasChunkRefs a where
  chunkRefs :: a -> S.Set UID

-- NOTE: 'OVERLAPPING' instance here because [Char] is instantiated with
-- `HasChunkRefs [a]`, but very inefficient. We already know the result will be
-- empty.
instance {-# OVERLAPPING #-} HasChunkRefs String where
  chunkRefs _ = S.empty
  {-# INLINABLE chunkRefs #-}

instance HasChunkRefs a => HasChunkRefs [a] where
  chunkRefs = S.unions . fmap chunkRefs
  {-# INLINABLE chunkRefs #-}

instance HasChunkRefs a => HasChunkRefs (NonEmpty a) where
  chunkRefs = S.unions . fmap chunkRefs
  {-# INLINABLE chunkRefs #-}

instance HasChunkRefs a => HasChunkRefs (Maybe a) where
  chunkRefs Nothing = S.empty
  chunkRefs (Just v) = chunkRefs v
  {-# INLINABLE chunkRefs #-}

instance (HasChunkRefs l, HasChunkRefs r) => HasChunkRefs (Either l r) where
  chunkRefs = either chunkRefs chunkRefs
  {-# INLINABLE chunkRefs #-}
