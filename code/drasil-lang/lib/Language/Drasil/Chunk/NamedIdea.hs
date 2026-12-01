{-# LANGUAGE TemplateHaskell #-}
-- | The lowest level of chunks in Drasil. It all starts with an identifier and a term.
module Language.Drasil.Chunk.NamedIdea (
  -- * Types
  IdeaDict, IdeaUIDRef(..),
  -- * Classes
  NamedIdea(..), Idea(..),
  -- * Constructors
  idea, idea',
  -- * Reference Helpers
  hideIdea, unhideIdea
) where

import Control.Lens ((^.), makeLenses, Lens')

import Drasil.Database (ChunkDB, UID, UIDRef, HasUID(..), HasChunkRefs(..),
  declareHasChunkRefs, Generically(..), IsChunk, hide, raw, unhide)
import Language.Drasil.NaturalLanguage.English.NounPhrase (NP)

-- | A NamedIdea is a 'term' that we've identified (has a 'UID') as being worthy
-- of naming.
class IsChunk c => NamedIdea c where
  -- | Lens to the term (an 'NP').
  term :: Lens' c NP

-- | An 'Idea' is the combination of a 'NamedIdea' and a 'CommonIdea'. In other
-- words, it /may/ have an acronym/abbreviation.
class NamedIdea c => Idea c where
  -- | Get the acronym/abbreviation.
  getA :: c -> Maybe String

-- | A reference to any chunk that is an 'Idea', retaining its 'Idea' constraint.
data IdeaUIDRef where
  IdeaUIDRef :: Idea t => UIDRef t -> IdeaUIDRef

-- | Create an 'IdeaUIDRef' directly from an 'Idea' chunk.
hideIdea :: Idea t => t -> IdeaUIDRef
hideIdea = IdeaUIDRef . hide

-- | Unhide an 'IdeaUIDRef's short and full names.
unhideIdea :: IdeaUIDRef -> ChunkDB -> Maybe (String, NP)
unhideIdea (IdeaUIDRef u) db = do
  c <- unhide u db
  sh <- getA c
  pure (sh, c ^. term)

instance Eq           IdeaUIDRef where IdeaUIDRef a == IdeaUIDRef b = raw a == raw b
instance Ord          IdeaUIDRef where compare (IdeaUIDRef a) (IdeaUIDRef b) = compare (raw a) (raw b)
instance HasChunkRefs IdeaUIDRef where chunkRefs (IdeaUIDRef u) = chunkRefs u

-- | 'IdeaDict' is the canonical dictionary associated to an 'Idea'.
-- Contains a 'UID' and a term that could have an abbreviation ('Maybe' 'String').
--
-- Ex. The project name "Double Pendulum" may have the abbreviation "DblPend".
data IdeaDict = IdeaDict {
  _uu :: UID,
  _np :: NP,
  mabbr :: Maybe String
}
declareHasChunkRefs ''IdeaDict
makeLenses ''IdeaDict

-- | Equal if 'UID's are equal.
instance Eq        IdeaDict where a == b = a ^. uid == b ^. uid
-- | Finds the 'UID' of the 'IdeaDict' used to make the 'IdeaDict'.
instance HasUID    IdeaDict where uid = uu
-- | Finds the term ('NP') of the 'IdeaDict' used to make the 'IdeaDict'.
instance NamedIdea IdeaDict where term = np
-- | Finds the abbreviation of the 'IdeaDict'.
instance Idea      IdeaDict where getA = mabbr

-- | Construct an 'IdeaDict' (/with/ an acronym/abbreviation).
idea ::
  -- | The 'UID'.
  UID ->
  -- | The 'term' being declared.
  NP ->
  -- | The 'term's acronym/abbreviation.
  String -> IdeaDict
idea u t accAbbr = IdeaDict u t (Just accAbbr)

-- | Construct an 'IdeaDict' (/without/ an acronym/abbreviation).
idea' ::
  -- | The 'UID'.
  UID ->
  -- | The 'term' being declared.
  NP -> IdeaDict
idea' u t = IdeaDict u t Nothing
