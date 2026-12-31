{-# LANGUAGE TemplateHaskell #-}
-- | Defines types and functions to gather all the information needed for
-- abstract layout.
module Language.Drasil.Layout.Options (
    LayoutOptions
  , sysdb, stg, notation
  , piSys
) where

import Control.Lens (makeLenses)

import Drasil.Database (ChunkDB)

import Language.Drasil.Nugget.Notation (Notation)
import Language.Drasil.Nugget.Stages (Stage)

-- | Layout options contains a database, a stage, and notation choice.
data LayoutOptions =
  PI { _sysdb :: ChunkDB
     , _stg :: Stage
     , _notation :: Notation
     }
makeLenses ''LayoutOptions

-- | Smart constructor for LayoutOptions
piSys :: ChunkDB -> Stage -> Notation -> LayoutOptions
piSys = PI
