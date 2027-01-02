{-# OPTIONS_GHC -Wno-redundant-constraints #-}
{-# LANGUAGE TemplateHaskell #-}
-- | Defines a type used to hold referencing information.
module Language.Drasil.Document.Reference (
  -- * Type
  Reference(Reference),
  -- * Constructors
  ref, refS, namedRef, complexRef, namedComplexRef
) where

import Control.Lens ((^.), makeLenses)

import Drasil.Database (UID, HasUID(..), IsChunk, hide, HasChunkRefs(..))

import Language.Drasil.Document.Labels (LblType, HasRefAddress(..))
import Language.Drasil.Document.ShortName (HasShortName(..), ShortName)
import Language.Drasil.Sentence (Sentence, SentenceF(Ref), RefInfo(..), RefCh(..))

-- | A Reference contains the identifier ('UID'), a reference address ('LblType'),
-- a human-readable shortname ('ShortName'), and any extra information about the reference ('RefInfo').
data Reference = Reference
  { _ui :: UID
  ,  ra :: LblType
  ,  sn :: ShortName}
makeLenses ''Reference

instance HasChunkRefs Reference where
  chunkRefs (Reference _ _ s) = chunkRefs s

-- | Equal if 'UID's are equal.
instance Eq            Reference where a == b = (a ^. uid) == (b ^. uid)
-- | Finds the 'UID' of a 'Reference'.
instance HasUID        Reference where uid = ui
-- | Finds the reference address contained in a 'Reference' (through a 'LblType').
instance HasRefAddress Reference where getRefAdd = ra
-- | Finds the shortname of the reference address used for the 'Reference'.
instance HasShortName  Reference where shortname = sn
{--- Finds the reference information of a 'Reference'.
instance Referable Reference where
  refAdd r = r ^. ui
  renderRef = ra-}

-------------------------------

-- | Projector function that creates a 'Reference' from something 'Referable'.
ref :: (IsChunk r, HasRefAddress r, HasShortName r) => r -> Reference
ref r = Reference (r ^. uid) (getRefAdd r) (shortname r)

-- | Takes something referable and wraps a reference to it into a 'Sentence'.
refS :: (IsChunk r, HasRefAddress r, HasShortName r) => r -> Sentence
refS r = namedRef r mempty

-- | Takes a 'Reference' with a name to be displayed and wraps it into a 'Sentence'.
-- Does not overwrite the shortname contained in the reference, but will only display as the given 'Sentence'.
namedRef :: (IsChunk r, HasRefAddress r, HasShortName r) => r -> Sentence -> Sentence
namedRef r s = namedComplexRef r s None

-- | Takes a 'Reference' with additional display info. Uses the internal shortname for its display name.
complexRef :: (IsChunk r, HasRefAddress r, HasShortName r) => r -> RefInfo -> Sentence
complexRef r ri = Ref $ RC (hide r) mempty ri

-- | Takes a 'Reference' with a name to be displayed and any additional information and wraps it into a 'Sentence'.
-- Does not overwrite the shortname contained in the reference, but will only display as the given 'Sentence' along with the given 'RefInfo'.
namedComplexRef :: (IsChunk r, HasRefAddress r, HasShortName r) => r -> Sentence -> RefInfo -> Sentence
namedComplexRef r ri = Ref . RC (hide r) ri
