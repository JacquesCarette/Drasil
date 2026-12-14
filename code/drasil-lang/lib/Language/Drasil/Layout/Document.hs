-- | Defines functions to transform Drasil-based documents into a printable version.
module Language.Drasil.Layout.Document (
  makeDocument, makeProject
) where

import Control.Lens ((^.))
import Data.Bifunctor (bimap, second)

import Language.Drasil.Sentence.Fold (foldlSent_)
-- TODO: this should be 'exploded' to below Document
import Language.Drasil.Document.Sections (Document(..), Section(..))
import Language.Drasil.Document.Core (ItemType(..),
  ListType(..), RawContent(..), LabelledContent(..), Contents(..),
  accessContents, HasCaption(..))
import Language.Drasil.Document.Labels (Referable(refAdd), getRefAdd, getAdd)
import Drasil.Document.Layout (mkProject)
import qualified Drasil.Document.Layout.Internal as P

import Language.Drasil.Layout.Citation (layCite)
import Language.Drasil.Layout.Expr (expr)
import Language.Drasil.Layout.ModelExpr (modelExpr)
import qualified Language.Drasil.Layout.Sentence as S (spec)
import qualified Language.Drasil.Layout.Hacky as Hack (LayoutOptions, lo, sysdb,
  bibURLStyle)
import Language.Drasil.Sentence (Sentence)

-- * Main Function

-- | Translates from 'Document' to a printable representation of 'P.Document'.
makeDocument :: Hack.LayoutOptions -> Document -> P.Document
makeDocument sm (Document titleLb authorName _ sections) =
  P.Document (spec sm titleLb) (spec sm authorName) (createLayout sm sections)
makeDocument sm (Notebook titleLb authorName sections) =
  P.Document (spec sm titleLb) (spec sm authorName) (createLayout' sm sections)

-- | Translates from 'Document' to a printable representation of 'P.Project'.
makeProject :: Hack.LayoutOptions -> Document -> P.Project
makeProject _ Notebook {} = error "Unsupported format: Notebook"
makeProject sm (Document titleLb authorName _ sections) =
  mkProject (spec sm titleLb) (spec sm authorName) (createFiles sm sections)

-- * Helpers

spec :: Hack.LayoutOptions -> Sentence -> P.Spec
spec lo = S.spec (lo ^. Hack.sysdb) (Hack.lo lo)

-- | Helper function for creating sections as Files.
createFiles :: Hack.LayoutOptions -> [Section] -> [P.File]
createFiles sm secs = file sm <$> secs'
  where
    secs' = concatMap (extractSubS 0) secs

-- | Helper function for creating sections as layout objects.
createLayout :: Hack.LayoutOptions -> [Section] -> [P.LayoutObj]
createLayout sm = fmap (sec sm 0)

createLayout' :: Hack.LayoutOptions -> [Section] -> [P.LayoutObj]
createLayout' sm = concatMap (cel sm 0)

-- | Helper for extracting subsections into their own sections.
extractSubS :: Int -> Section -> [(P.Depth, Section)]
extractSubS d x@(Section tl pcs ssc r)
  | d > 1 = [(d, x)]
  | otherwise = (d, Section tl pcs [] r) :
      concatMap (extractSubS (d + 1)) ssc

-- | Helper for converting a Section to a File
file :: Hack.LayoutOptions -> (P.Depth, Section) -> P.File
file sm (d, x@(Section titleLb pcs ssc _)) =
  P.File (spec sm titleLb) fn d los
  where
    refr = refAdd x
    fn = filter (/= ':') refr
    los = P.Header d (spec sm titleLb) (P.S refr) :
      fmap (lay sm) pcs <> fmap (sec sm (d + 1)) ssc

-- | Helper function for creating sections at the appropriate depth.
sec :: Hack.LayoutOptions -> Int -> Section -> P.LayoutObj
sec sm depth x@(Section titleLb pcs ssc _) = --FIXME: should ShortName be used somewhere?
  let refr = P.S (refAdd x) in
  P.HDiv [concat (replicate depth "sub") <> "section"]
  (P.Header depth (spec sm titleLb) refr :
   fmap (lay sm) pcs <> fmap (sec sm (depth + 1)) ssc) refr

cel :: Hack.LayoutOptions -> Int -> Section -> [P.LayoutObj]
cel sm depth x@(Section titleLb pcs ssc _) =
  let refr = P.S (refAdd x) in
  P.Cell [P.Header depth (spec sm titleLb) refr] :
   fmap (P.Cell . pure . lay sm) pcs <>
   fmap (P.Cell . cel sm (depth + 1)) ssc

-- | Helper that translates 'Contents' to a printable representation of 'P.LayoutObj'.
-- Called internally by 'layout'.
lay :: Hack.LayoutOptions -> Contents -> P.LayoutObj
lay sm (LlC x) = layLabelled sm x
lay sm (UlC x) = layUnlabelled sm (x ^. accessContents)

-- | Helper that translates 'LabelledContent's to a printable representation of 'P.LayoutObj'.
layLabelled :: Hack.LayoutOptions -> LabelledContent -> P.LayoutObj
layLabelled sm x@(LblC _ _ (Table hdr lls t b)) = P.Table ["table"]
  (fmap (spec sm) hdr : fmap (fmap (spec sm)) lls)
  (P.S $ getAdd $ getRefAdd x)
  b (spec sm t)
layLabelled sm x@(LblC _ _ (Figure c f wp hc))  = P.Figure
  (P.S $ getAdd $ getRefAdd x)
  (if hc == WithCaption then Just (spec sm c) else Nothing)
  f wp
layLabelled sm x@(LblC _ _ (Graph ps w h t))    = P.Graph
  (bimap (spec sm) (spec sm) <$> ps) w h (spec sm t)
  (P.S $ getAdd $ getRefAdd x)
layLabelled sm x@(LblC _ _ (Defini pairs)) =
  P.Definition (layPairs pairs) (P.S $ getAdd $ getRefAdd x)
  where layPairs = fmap (second (fmap (lay sm)))
layLabelled sm x@(LblC _ _ (DerivBlock h d))    = P.HDiv ["subsubsubsection"]
  (P.Header 3 (spec sm h) refr : fmap (layUnlabelled sm) d) refr
  where refr = P.S $ refAdd x <> "Deriv"
layLabelled sm (LblC _ _ rc)                    = layUnlabelled sm rc

-- | Helper that translates 'RawContent's to a printable representation of 'P.LayoutObj'.
-- Called internally by 'lay'.
layUnlabelled :: Hack.LayoutOptions -> RawContent -> P.LayoutObj
layUnlabelled sm (Table hdr lls t b) = P.Table ["table"]
  (fmap (spec sm) hdr : fmap (fmap (spec sm)) lls) (P.S "nolabel0") b (spec sm t)
layUnlabelled sm (Para c)         = P.Paragraph (spec sm $ foldlSent_ c)
layUnlabelled sm (EqnBlock c)     = P.EqnBlock (P.E (modelExpr (sm ^. Hack.sysdb) (Hack.lo sm) c))
layUnlabelled sm (DerivBlock h d) = P.HDiv ["subsubsubsection"]
  (P.Header 3 (spec sm h) refr : fmap (layUnlabelled sm) d) refr
  where refr = P.S "nolabel1"
layUnlabelled sm (Enumeration cs) = P.List $ makeL sm cs
layUnlabelled sm (Figure c f wp hc)  = P.Figure (P.S "nolabel2")
  (if hc == WithCaption then Just (spec sm c) else Nothing) f wp
layUnlabelled sm (Graph ps w h t) = P.Graph (bimap (spec sm) (spec sm) <$> ps)
                               w h (spec sm t) (P.S "nolabel6")
layUnlabelled sm (Defini pairs)  = P.Definition (layPairs pairs) (P.S "nolabel7")
  where layPairs = fmap (second (fmap temp))
        temp  y   = layUnlabelled sm (y ^. accessContents)
layUnlabelled sm (Bib bib)              = P.Bib (sm ^. Hack.bibURLStyle) $ layCite <$> bib
-- FIXME: `CodeBlock` should accept rendered `Doc`s rather than raw `Expr`s.
layUnlabelled sm (CodeBlock c)     = P.CodeBlock (P.E (expr (sm ^. Hack.sysdb) (Hack.lo sm) c))

-- | Translates lists to be printable.
makeL :: Hack.LayoutOptions -> ListType -> P.ListType
makeL sm (Bullet bs)      = P.Unordered   $ bimap (item sm) (fmap P.S) <$> bs
makeL sm (Numeric ns)     = P.Ordered     $ bimap (item sm) (fmap P.S) <$> ns
makeL sm (Simple ps)      = P.Simple      $ (\(x,y,z) -> (spec sm x, item sm y, P.S <$> z)) <$> ps
makeL sm (Desc ps)        = P.Desc        $ (\(x,y,z) -> (spec sm x, item sm y, P.S <$> z)) <$> ps
makeL sm (Definitions ps) = P.Definitions $ (\(x,y,z) -> (spec sm x, item sm y, P.S <$> z)) <$> ps

-- | Helper for translating list items to be printable.
item :: Hack.LayoutOptions -> ItemType -> P.ItemType
item sm (Flat i)     = P.Flat $ spec sm i
item sm (Nested t s) = P.Nested (spec sm t) (makeL sm s)
