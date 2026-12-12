{-# LANGUAGE TemplateHaskell #-}
-- | Defines types and functions to gather all the information needed for abstract layout.
module Language.Drasil.Layout.Options (
    LayoutOptions
  , BibURLStyle(..)
  , stg, notation, bibURLStyle
  , piSys
) where

import Control.Lens (makeLenses)

import Language.Drasil.Nugget.Notation (Notation)
import Language.Drasil.Nugget.Stages (Stage)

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
