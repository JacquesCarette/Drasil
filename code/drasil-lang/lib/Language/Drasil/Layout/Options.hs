{-# LANGUAGE TemplateHaskell #-}
-- | Defines types and functions to gather all the information needed for abstract layout.
module Language.Drasil.Layout.Options (
    LayoutOptions
  , BibURLStyle(..)
  , stg, notation, bibURLStyle
  , piSys
) where

import Control.Lens (makeLenses)

import Drasil.Document.Layout.Internal (BibURLStyle(..))
import Language.Drasil.Nugget.Notation (Notation)
import Language.Drasil.Nugget.Stages (Stage)

-- | Layout options contains a stage, a notation choice, and a bibliography
-- URL style.
data LayoutOptions =
  PI { _stg :: Stage
     , _notation :: Notation
     , _bibURLStyle :: BibURLStyle
     }
makeLenses ''LayoutOptions

-- | Smart constructor for LayoutOptions
piSys :: Stage -> Notation -> BibURLStyle -> LayoutOptions
piSys = PI
