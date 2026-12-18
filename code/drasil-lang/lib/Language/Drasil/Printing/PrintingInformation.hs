{-# LANGUAGE TemplateHaskell #-}
-- | Defines types and functions to gather all the information needed for
-- printing.
module Language.Drasil.Printing.PrintingInformation (
    PrintingInformation
  , BibURLStyle(..)
  , sysdb, stg, notation, bibURLStyle
  , piSys
) where

import Control.Lens (makeLenses)

import Drasil.Database (ChunkDB)
import Drasil.Document.Layout.Internal (BibURLStyle(..))
import Language.Drasil.Nugget.Notation (Notation)
import Language.Drasil.Nugget.Stages (Stage)

-- | Printing information contains a database, a stage, and a printing configuration.
data PrintingInformation =
  PI { _sysdb :: ChunkDB
     , _stg :: Stage
     , _notation :: Notation
     , _bibURLStyle :: BibURLStyle
     }
makeLenses ''PrintingInformation

-- | Builds a document's printing information based on the system information.
piSys :: ChunkDB -> Stage -> Notation -> BibURLStyle -> PrintingInformation
piSys = PI
