{- This code really doesn't belong here, but it didn't belong in drasil-printers
   either! It will need to find a proper home, later. Right now, it needs to be
   'here' because it depends on things defined in this package
-}
module Drasil.Database.SearchTools (
  -- * Types
  TermAbbr(..),
  -- * Resolvers
  termResolve
) where

import Control.Lens ((^.))

import Drasil.Database (ChunkDB, UID, find)
import Language.Drasil

-- This is only needed for as long as `TypedUIDRef` is underused.
data TermAbbr = TermAbbr { longForm :: NP, shortForm :: Maybe String }

-- | Search for a chunk that is an instance of 'Idea' and return its "term" and
-- abbreviation, erroring out if it doesn't exist.
termResolve :: (NP -> Maybe String -> c) -> ChunkDB -> UID -> c
termResolve f db trg
  | (Just c) <- find trg db :: Maybe IdeaDict            = go f c
  | (Just c) <- find trg db :: Maybe CI                  = go f c
  | (Just c) <- find trg db :: Maybe ConceptChunk        = go f c
  | otherwise = error $ "Term: `" <> show trg <> "` not found in TermMap"
  where
    go :: Idea t => (NP -> Maybe String -> c) -> t -> c
    go f' c = f' (c ^. term) (getA c)
