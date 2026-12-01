{-# Language TemplateHaskell #-}
-- | Even though we do not have 'Label's per se, here we define the
-- different ways of construction  ways to mark labels.
module Language.Drasil.Document.Labels (
  -- * Types
    LblType(RP, Citation, URI), IRefProg(..)
  -- * Classes
  , HasRefAddress(..), Referable(..)
  -- * 'LblType' accessor
  , getAdd
  -- * 'IRefProg' constructors
  , name, (+::+), raw, defer, prepend
) where

import Drasil.Database (UIDRef, IsChunk, HasChunkRefs(..), declareHasChunkRefs,
  Generically(..))
import Language.Drasil.Chunk.NamedIdea (Idea)

-- | Applying different pieces of information for a reference.
-- An RP is a decorated internal reference.
-- Citation is a citation.
-- URI is for URLs and other external links.
data LblType =
    RP IRefProg String
  | Citation String
  | URI String

-- | Created for different forms of references. Used in 'LblType'.
data IRefProg where
  -- | Deferred lookup; done later. Used for domains in a 'ConceptInstance'.
  Deferred :: Idea t => UIDRef t -> IRefProg
  -- | Lifts a 'String' into a 'RefProg'.
  RS       :: String -> IRefProg
  -- | Concatenates with two subprograms.
  RConcat  :: IRefProg -> IRefProg -> IRefProg
  -- | The 'Symbol' to insert the 'ShortName' directly.
  Name     :: IRefProg

instance HasChunkRefs IRefProg where
  chunkRefs (Deferred u)  = chunkRefs u
  chunkRefs (RS _)        = mempty
  chunkRefs (RConcat a b) = chunkRefs a <> chunkRefs b
  chunkRefs Name          = mempty

declareHasChunkRefs '' LblType

-- | Members must have a reference address.
class HasRefAddress b where
  -- | Provides the ability to hold a reference address.
  getRefAdd :: b -> LblType

-- | Members of this class have the ability to be referenced.
class (IsChunk s, HasRefAddress s) => Referable s where
  -- | The referencing address (what we're linking to).
  -- Only visible in the source (tex/html).
  refAdd    :: s -> String
  -- | Alternate form of reference.
  renderRef :: s -> LblType

-- | Retrieves the 'String' contained in a 'LblType'.
getAdd :: LblType -> String
getAdd (RP _ s)     = s
getAdd (Citation s) = s
getAdd (URI s)      = s

-- | Constructor that gets the 'Name' of an 'IRefProg'.
name :: IRefProg
name = Name

-- | Constructor that concatenates two subprograms.
(+::+) :: IRefProg -> IRefProg -> IRefProg
(+::+) = RConcat

-- | Constructor for a 'String' into an 'IRefProg'.
raw :: String -> IRefProg
raw = RS

-- | Constructor to defer a 'UIDRef' lookup; done later.
defer :: Idea t => UIDRef t -> IRefProg
defer = Deferred

-- | Prepends a 'String' to an 'IRefProg'.
prepend :: String -> IRefProg
prepend s = RS s +::+ RS ":" +::+ Name
