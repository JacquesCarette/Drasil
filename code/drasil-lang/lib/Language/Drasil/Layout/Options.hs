{-# LANGUAGE TemplateHaskell #-}
-- | Defines types and functions to gather all the information needed for abstract layout.
module Language.Drasil.Layout.Options (
    LayoutOptions
  , stg, notation
  , piSys
) where

import Control.Lens (makeLenses)

import Language.Drasil.Nugget.Notation (Notation)
import Language.Drasil.Nugget.Stages (Stage)

-- | Layout options contains a stage, and notation choice.
data LayoutOptions =
  PI { _stg :: Stage
     , _notation :: Notation
     }
makeLenses ''LayoutOptions

-- | Smart constructor for LayoutOptions
piSys :: Stage -> Notation -> LayoutOptions
piSys = PI
