module Language.Drasil.Printing.Citation (layCite) where

import Control.Lens ((^.))
import Data.Maybe (mapMaybe)

import Drasil.Database (showUID)
import qualified Language.Drasil.Nugget.Date as L (Month(..))
import qualified Language.Drasil.Nugget.People as L (Person, fullName,
  rendPersLFM, rendPersLFM', rendPersLFM'')
import Language.Drasil.Document.Citation.Core (Citation, citeKind)
import qualified Language.Drasil.Document.Citation.Components as L (CitationKind(..))
import Language.Drasil.Document.Citation.Components (CiteField(..), HasFields(..), HP(..))
import qualified Drasil.Document.Layout.Internal as DL

import Language.Drasil.Printing.PrintingInformation (BibURLStyle(..))

-- | For importing a bibliography.
layCite :: BibURLStyle -> Citation -> DL.Citation
layCite bus c =
  DL.Cite (showUID c) (layKind $ c ^. citeKind) (layFields bus $ c ^. getFields)

-- | Translates 'CiteField's. Unless the style is 'ExplicitURLs', an entry with
-- a URL and a title has its title linked to the URL.
layFields :: BibURLStyle -> [CiteField] -> [DL.CiteField]
layFields ExplicitURLs fs = layField <$> fs
layFields bus fs  -- FIXME: Avoid 3 passes over the list.
  | [url] <- [u | HowPublished (URL u) <- fs]
  , [_]   <- [t | Title t <- fs]
  = mapMaybe (hyperlinkTitle bus url) fs
  | otherwise = layField <$> fs

-- | Links a title to the URL. 'HyperlinkedTitles' also drops the URL field.
hyperlinkTitle :: BibURLStyle -> String -> CiteField -> Maybe DL.CiteField
hyperlinkTitle _ url (Title t) = Just $ DL.Title $ DL.Ref DL.External url (DL.S t)
hyperlinkTitle HyperlinkedTitles _ (HowPublished (URL _)) = Nothing
hyperlinkTitle _ _ f = Just $ layField f

-- | Helper for translating 'Citefield's into a printable representation of 'DL.CiteField's
layField :: CiteField -> DL.CiteField
layField (Address      s)        = DL.Address      $ DL.S s
layField (Author       p)        = DL.Author       $ layPerson <$> p
layField (BookTitle    b)        = DL.BookTitle    $ DL.S b
layField (Chapter      c)        = DL.Chapter      c
layField (Edition      e)        = DL.Edition      e
layField (Editor       e)        = DL.Editor       $ layPerson <$> e
layField (Institution  i)        = DL.Institution  $ DL.S i
layField (Journal      j)        = DL.Journal      $ DL.S j
layField (Month        m)        = DL.Month        $ layMonth m
layField (Note         n)        = DL.Note         $ DL.S n
layField (Number       n)        = DL.Number       n
layField (Organization o)        = DL.Organization $ DL.S o
layField (Pages        p)        = DL.Pages        p
layField (Publisher    p)        = DL.Publisher    $ DL.S p
layField (School       s)        = DL.School       $ DL.S s
layField (Series       s)        = DL.Series       $ DL.S s
layField (Title        t)        = DL.Title        $ DL.S t
layField (Type         t)        = DL.Type         $ DL.S t
layField (Volume       v)        = DL.Volume       v
layField (Year         y)        = DL.Year         y
layField (HowPublished (URL  u)) = DL.HowPublished (DL.URL  $ DL.S u)
layField (HowPublished (Verb v)) = DL.HowPublished (DL.Verb $ DL.S v)

-- | Helper for translating a 'L.CitationKind' into the layout language's.
layKind :: L.CitationKind -> DL.CitationKind
layKind L.Article       = DL.Article
layKind L.Book          = DL.Book
layKind L.Booklet       = DL.Booklet
layKind L.InBook        = DL.InBook
layKind L.InCollection  = DL.InCollection
layKind L.InProceedings = DL.InProceedings
layKind L.Manual        = DL.Manual
layKind L.MThesis       = DL.MThesis
layKind L.Misc          = DL.Misc
layKind L.PhDThesis     = DL.PhDThesis
layKind L.Proceedings   = DL.Proceedings
layKind L.TechReport    = DL.TechReport
layKind L.Unpublished   = DL.Unpublished

-- | Helper for translating a 'L.Month' into the layout language's.
layMonth :: L.Month -> DL.Month
layMonth L.Jan = DL.Jan
layMonth L.Feb = DL.Feb
layMonth L.Mar = DL.Mar
layMonth L.Apr = DL.Apr
layMonth L.May = DL.May
layMonth L.Jun = DL.Jun
layMonth L.Jul = DL.Jul
layMonth L.Aug = DL.Aug
layMonth L.Sep = DL.Sep
layMonth L.Oct = DL.Oct
layMonth L.Nov = DL.Nov
layMonth L.Dec = DL.Dec

-- | Helper for translating a 'L.Person' into the layout language's, which
-- holds their name in each form that citations use.
layPerson :: L.Person -> DL.Person
layPerson p = DL.Person {
    DL.fullName      = L.fullName p
  , DL.rendPersLFM   = L.rendPersLFM p
  , DL.rendPersLFM'  = L.rendPersLFM' p
  , DL.rendPersLFM'' = L.rendPersLFM'' p
  }
