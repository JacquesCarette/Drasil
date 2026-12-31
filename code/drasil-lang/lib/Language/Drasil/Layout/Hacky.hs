{-# LANGUAGE TemplateHaskell #-}
-- | A copy of the old layout options, kept in place to make the transition easier
module Language.Drasil.Layout.Hacky (
    LayoutOptions
  , sysdb, stg, notation, bibURLStyle
  , piSys, lo
) where

import Control.Lens (makeLenses, (^.))

import Drasil.Database (ChunkDB)

import qualified Language.Drasil.Layout.Options as O
import Language.Drasil.Nugget.Notation (Notation)
import Language.Drasil.Nugget.Stages (Stage)

-- | Layout options contains a database, a stage, a notation choice, and a
-- bibliography URL style.
data LayoutOptions =
  PI { _sysdb :: ChunkDB
     , _stg :: Stage
     , _notation :: Notation
     , _bibURLStyle :: O.BibURLStyle
     }
makeLenses ''LayoutOptions

-- | Smart constructor for LayoutOptions
piSys :: ChunkDB -> Stage -> Notation -> O.BibURLStyle -> LayoutOptions
piSys = PI

lo :: LayoutOptions -> O.LayoutOptions
lo sm = O.piSys (sm ^. stg) (sm ^. notation) (sm ^. bibURLStyle)
