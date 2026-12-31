{-# LANGUAGE TemplateHaskell #-}
-- | Defines types and functions for General Definitions.
module Theory.Drasil.GenDefn (
  -- * Type
  GenDefn,
  -- * Constructors
  gd, gdNoRefs,
  -- * Functions
  getEqModQdsFromGd
) where

import Control.Lens ((^.), view, makeLenses)
import qualified Data.Set as Set

import Drasil.Database (HasUID(..), showUID, HasChunkRefs(..))
import Language.Drasil
import Language.Drasil.Document
import Drasil.Metadata.TheoryConcepts (genDefn)
import Theory.Drasil.Components.Derivation (Derivation, MayHaveDerivation(derivations))
import Theory.Drasil.ModelKinds (ModelKind, getEqModQds)

-- | A general definition is a 'ModelKind' that may have units, a derivation,
-- references (as 'DecRef's), a shortname, a reference address, and notes.
data GenDefn = GD { _mk    :: ModelKind ModelExpr
                  , gdUnit :: Maybe UnitDefn -- TODO: Should be derived from the ModelKinds
                  , _deri  :: Maybe Derivation
                  , _rf    :: [DecRef]
                  , _sn    :: ShortName
                  , _ra    :: String -- RefAddr
                  , _notes :: [Sentence]
                  }
makeLenses ''GenDefn

instance HasChunkRefs GenDefn where
  chunkRefs (GD mkd mu md drs s _ ns) = mconcat
    [ chunkRefs mkd -- FIXME: This is strictly incorrect, but what we need
                    -- right now or else Drasil will fail. It relies on things
                    -- that are not placed in the ChunkDB, e.g., QDefinitions.
    , mu'
    , chunkRefs md
    , chunkRefs drs
    , chunkRefs s
    , chunkRefs ns
    ]
    where mu' = foldMap (Set.singleton . (^. uid)) mu

-- | Finds the 'UID' of a 'GenDefn'.
instance HasUID             GenDefn where uid         = mk . uid
-- | Finds the term ('NP') of the 'GenDefn'.
instance NamedIdea          GenDefn where term        = mk . term
-- | Finds the idea contained in the 'GenDefn'.
instance Idea               GenDefn where getA        = getA . (^. mk)
-- | Finds the definition of the 'GenDefn'.
instance Definition         GenDefn where defn        = mk . defn
-- | Converts the 'GenDefn's related expression into a 'ModelExpr'.
instance Express            GenDefn where express     = express . (^. mk)
-- | Finds the derivation of the 'GenDefn'. May contain Nothing.
instance MayHaveDerivation  GenDefn where derivations = deri
-- | Finds 'DecRef's contained in the 'GenDefn'.
instance HasDecRef          GenDefn where getDecRefs  = rf
-- | Finds the 'ShortName' of the 'GenDefn'.
instance HasShortName       GenDefn where shortname     = view sn
-- | Finds the reference address of the 'GenDefn'.
instance HasRefAddress      GenDefn where getRefAdd l = RP (prepend $ abrv l) (view ra l)
-- | Finds the units of the 'GenDefn'.
instance HasAdditionalNotes GenDefn where getNotes    = notes
-- | Finds the units of the 'GenDefn'.
instance MayHaveUnit        GenDefn where getUnit     = gdUnit
-- | Finds the idea of a 'GenDefn' (abbreviation).
instance CommonIdea         GenDefn where abrv _      = abrv genDefn
-- | Finds the reference address of a 'GenDefn'.
instance Referable          GenDefn where
  refAdd      = view ra
  renderRef l = RP (prepend $ abrv l) (refAdd l)

-- | Smart constructor for general definitions.
gd :: ModelKind ModelExpr -> Maybe UnitDefn ->
  Maybe Derivation -> [DecRef] -> String -> [Sentence] -> GenDefn
gd mkind _   _     []   _  = error $ "Source field of " <> showUID mkind <> " is empty"
gd mkind u derivs refs sn_ =
  GD mkind u derivs refs (shortname' $ S sn_) (prependAbrv genDefn sn_)

-- | Smart constructor for general definitions with no references.
gdNoRefs :: ModelKind ModelExpr -> Maybe UnitDefn ->
  Maybe Derivation -> String -> [Sentence] -> GenDefn
gdNoRefs mkind u derivs sn_ =
  GD mkind u derivs [] (shortname' $ S sn_) (prependAbrv genDefn sn_)

-- | Grab all related 'QDefinitions' from a list of general definitions.
getEqModQdsFromGd :: [GenDefn] -> [ModelQDef]
getEqModQdsFromGd = getEqModQds . fmap _mk
