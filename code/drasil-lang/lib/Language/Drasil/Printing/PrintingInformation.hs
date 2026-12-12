{-# LANGUAGE TemplateHaskell #-}
-- | Defines types and functions to gather all the information needed for
-- printing.
module Language.Drasil.Printing.PrintingInformation (
    PrintingInformation
  , Notation(..)
  , BibURLStyle(..)
  , sysdb, stg, notation, bibURLStyle
  , piSys
) where

import Control.Lens (makeLenses)

import Drasil.Database (ChunkDB)
import Language.Drasil.Stages (Stage)

-- | Notation can be scientific or for engineering.
data Notation = Scientific
              | Engineering

-- | How a bibliography entry presents the URL of a source published online.
--
-- The right choice depends on where the document will be read:
--
--   * On paper, readers can only follow a URL they can read, so it must be
--     written out: 'ExplicitURLs' or 'HyperlinkedTitlesAndExplicitURLs'.
--   * On a screen, where the title can be hyperlinked: 'HyperlinkedTitles' or
--     'HyperlinkedTitlesAndExplicitURLs'.
--
-- MLA and APA both accept omitting the URL, but only for works read online:
-- <https://style.mla.org/accessible-links-in-entries/>,
-- <https://apastyle.apa.org/style-grammar-guidelines/paper-format/accessibility/urls>.
data BibURLStyle
  = ExplicitURLs
    -- ^ Plain title, printed URL.
  | HyperlinkedTitles
    -- ^ Title linked to the URL, no printed URL. Good for screen-only documents.
  | HyperlinkedTitlesAndExplicitURLs
    -- ^ Title linked to the URL, and printed URL.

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
