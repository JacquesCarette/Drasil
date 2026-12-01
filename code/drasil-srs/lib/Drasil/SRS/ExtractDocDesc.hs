-- | Defines functions to extract certain kinds of information from a document.
-- Mainly used to pull the 'UID's of chunks out of 'Sentence's and 'Expr's.
module Drasil.SRS.ExtractDocDesc (
  getDocDesc, egetDocDesc,
  sentencePlate,
  extractUnits,
  collectDocumentAbbreviations,
  TermAbbr(..), termResolve
) where

import Control.Lens ((^.))
import Data.Functor.Constant (Constant(Constant))
import Data.Generics.Multiplate (appendPlate, foldFor, purePlate, preorderFold)
import Data.List (nub, partition, (\\))
import Data.Maybe (maybeToList, mapMaybe, isJust)
import qualified Data.Set as Set

-- Vocabulary
import Drasil.Metadata.Documentation (requirement, assumption, goalStmt, refBy, refName)
import Drasil.Metadata.TheoryConcepts (dataDefn, genDefn, inModel, thModel)

import Drasil.Database (ChunkDB, HasUID(..), UID, find, findOrErr)
import Language.Drasil
import Language.Drasil.Document (HasContents, Section(Section),
  sentToExp, extractSents, extractSents', extractMExprs, getSec)
import Language.Drasil.Development (shortdep)
import Theory.Drasil (Derivation(..), MayHaveDerivation(..))

import Drasil.SRS.DocumentLanguage.Core
import Drasil.SRS.GetChunks (resolveAllVars)
import Drasil.SRS.Sections.SpecificSystemDescription (inDataConstTbl, outDataConstTbl)

-- | Creates a section contents plate that contains diferrent system subsections.
secConPlate :: Monoid b => (forall a. HasContents a => [a] -> b) ->
  ([Section] -> b) -> DLPlate (Constant b)
secConPlate mCon mSec = preorderFold $ purePlate {
  refSec = Constant <$> \(RefProg c _) -> mCon [c],
  introSub = Constant <$> \case
    (IOrgSec _) -> mempty
    _ -> mempty,
  gsdSub = Constant <$> \case
    (SysCntxt c) -> mCon c
    (UsrChars c) -> mCon c
    (SystCons c s) -> mCon c `mappend` mSec s,
  pdSec = Constant <$> \(PDProg _ s _) -> mSec s,
  pdSub = Constant <$> \case
    (TermsAndDefs _ _) -> mempty
    (PhySysDesc _ lc c) -> mCon [lc] `mappend` mCon c
    (Goals _ _) -> mempty,
  scsSub = Constant <$> \case
    (Constraints _ c) -> mCon [inDataConstTbl c]
    (CorrSolnPpties c cs) -> mCon [outDataConstTbl c] `mappend` mCon cs
    _ -> mempty,
  reqSub = Constant <$> \case
    (FReqsSub _ c) -> mCon c
    (NonFReqsSub _) -> mempty,
  offShelfSec = Constant <$> \(OffShelfSolnsProg c) -> mCon c,
  appendSec = Constant <$> \(AppndxProg c) -> mCon c
}

-- | Creates a section plate for expressions.
exprPlate :: DLPlate (Constant [ModelExpr])
exprPlate = sentencePlate (concatMap sentToExp) `appendPlate` secConPlate (concatMap extractMExprs)
  (concatMap egetSec) `appendPlate` (preorderFold $ purePlate {
  scsSub = Constant <$> \case
    (TMs _ _ t)   -> go t
    (DDs _ _ d _) -> go d
    (GDs _ _ g _) -> go g
    (IMs _ _ i _) -> go i
    _ -> [],
  auxConsSec = Constant <$> \(AuxConsProg qdef) -> go qdef
  }) where
      go :: Express a => [a] -> [ModelExpr]
      go = fmap express

-- | Helper that extracts a list of some type from the 'DLPlate' and 'DocDesc'.
fmGetDocDesc :: DLPlate (Constant [a]) -> DocDesc -> [a]
fmGetDocDesc p = concatMap (foldFor docSec p)

-- | Extracts expressions from the document description ('DocDesc') and default 'DLPlate'.
egetDocDesc :: DocDesc -> [ModelExpr]
egetDocDesc = fmGetDocDesc exprPlate

-- | Extracts expressions from a 'Section'.
egetSec :: Section -> [ModelExpr]
egetSec (Section _ pcs ssc _) = concatMap extractMExprs pcs <> concatMap egetSec ssc

-- | Creates a 'Sentence' plate.
sentencePlate :: Monoid a => ([Sentence] -> a) -> DLPlate (Constant a)
sentencePlate f = appendPlate (secConPlate (f . extractSents') $ f . concatMap getSec) $
  preorderFold $ purePlate {
    introSec = Constant . f <$> \(IntroProg s1 s2s s3) -> s1 : (s2s <> concatMap getIntroSub s3),
    introSub = Constant . f <$> getIntroSub,
    stkSub = Constant . f <$> \case
      (Client s) -> [s]
      Cstmr -> [],
    pdSec = Constant . f <$> \(PDProg s secs pds) -> s : concatMap getSec secs <> concatMap getPDSub pds,
    pdSub = Constant . f <$> \case
      (TermsAndDefs Nothing cs) -> def cs
      (TermsAndDefs (Just s) cs) -> s : def cs
      (PhySysDesc s lc cs) -> s <> extractSents lc <> extractSents' cs
      (Goals s c) -> s <> def c,
    scsSub = Constant . f <$> \case
      (Assumptions c) -> def c
      (TMs s _ t)   -> s <> def t <> notes t
      (DDs s _ d _) -> s <> der d <> notes d
      (GDs s _ d _) -> s <> def d <> der d <> notes d
      (IMs s _ d _) -> s <> der d <> notes d
      (Constraints s _) -> [s]
      (CorrSolnPpties _ cs) -> extractSents' cs,
    reqSub = Constant . f <$> \case
      (FReqsSub c lcs) -> def c <> extractSents' lcs
      (NonFReqsSub c) -> def c,
    lcsSec = Constant . f <$> \(LCsProg c) -> def c,
    ucsSec = Constant . f <$> \(UCsProg c) -> def c,
    traceSec = Constant . f <$> \(TraceabilityProg progs) ->
      concatMap (\(TraceConfig _ ls s _ _) -> s : ls) progs,
    auxConsSec = Constant . f <$> \(AuxConsProg qdef) -> def qdef
  } where
    def :: Definition a => [a] -> [Sentence]
    def = fmap (^. defn)

    getIntroSub :: IntroSub -> [Sentence]
    getIntroSub (IPurpose (CustomPurp ps)) = concat ps
    getIntroSub (IPurpose (StdPurp _)) = []
    getIntroSub (IScope s) = [s]
    getIntroSub (IChar s1 s2 s3) = s1 <> s2 <> s3
    getIntroSub (IOrgSec s1) = maybeToList s1

    der :: MayHaveDerivation a => [a] -> [Sentence]
    der = concatMap (getDerivSent . (^. derivations))

    getDerivSent :: Maybe Derivation -> [Sentence]
    getDerivSent Nothing = []
    getDerivSent (Just (Derivation h s)) = h : s

    notes :: HasAdditionalNotes a => [a] -> [Sentence]
    notes = concatMap (^. getNotes)

    getPDSub :: PDSub -> [Sentence]
    getPDSub (TermsAndDefs ms c) = def c <> foldMap pure ms
    getPDSub (PhySysDesc s lc cs) = s <> extractSents lc <> extractSents' cs
    getPDSub (Goals s c) = s <> def c

-- | Extracts 'Sentence's from a document description.
getDocDesc :: DocDesc -> [Sentence]
getDocDesc = fmGetDocDesc (sentencePlate id)
-- ^ FIXME: We want all Sentences from a document (not necessarily a document
-- description), so we use this function. But 'sentencePlate' does not include
-- all 'Sentence's! Some only appear when rendering (at least, after
-- `mkSections` is used on a `DocDesc` to create `[Section]`).

-- | Constructs the unit definitions ('UnitDefn's) found in the document description ('DocDesc') from a database ('ChunkDB').
extractUnits :: DocDesc -> ChunkDB -> [UnitDefn]
extractUnits dd cdb = collectUnitDeps cdb $ resolveAllVars (getDocDesc dd) (egetDocDesc dd) cdb

-- | For a given list of 'Quantity's, collects the 'UnitDefn's dependencies of
-- their units (i.e., what units their units are defined with).
collectUnitDeps :: Quantity c => ChunkDB -> [c] -> [UnitDefn]
collectUnitDeps db = go . mapMaybe (getUnitLup db)
  where
    go [] = []
    go us = let (showEm, dontShowEm) = partition shouldShow us
             in showEm <> go (fmap (`findOrErr` db) $ nub $ concatMap getUnits dontShowEm)

    -- Rules:
    -- 1. Fundamental and derived SI units have their own symbols and are shown
    --    in the Table of Units.
    -- 2. Defined (compound) units, including scaled ones like millimetre, are
    --    broken down into their constituent units.
    shouldShow ud =
      case unitSymbol ud of
        BaseSI{}    -> True
        DerivedSI{} -> True
        Defined{}   -> False

getUnitLup :: HasUID c => ChunkDB -> c -> Maybe UnitDefn
getUnitLup m c = getUnit (findOrErr (c ^. uid) m :: DefinedQuantityDict)

collectDocumentAbbreviations :: [UID] -> [Section] -> ChunkDB -> [TermAbbr]
collectDocumentAbbreviations rms renderedSecs cdb =
  filter (isJust . shortForm) allTerms
  where
    -- Terms found in the document using the list of `Sentence`s extracted from
    -- the sections.
    foundInDoc = concatMap (Set.toList . shortdep) $ concatMap getSec renderedSecs
    -- Terms that could not be found in `Sentence`s, but are important to
    -- include in the table of abbreviations and acronyms.
    missingFromDocHACK = (^. uid) <$> [assumption, dataDefn, genDefn, goalStmt,
      inModel, requirement, thModel, refName, refBy]
    -- Filter out the system name and duplicates
    filtered = nub (foundInDoc <> missingFromDocHACK) \\ rms
    allTerms = termResolve TermAbbr cdb <$> filtered

-- This is only needed for as long as `TypedUIDRef` is underused.
data TermAbbr = TermAbbr { longForm :: NP, shortForm :: Maybe String }

-- | Search for a chunk that is an instance of 'Idea' and return its "term" and
-- abbreviation, erroring out if it doesn't exist.
termResolve :: (NP -> Maybe String -> c) -> ChunkDB -> UID -> c
termResolve f db trg
  | (Just c) <- find trg db :: Maybe IdeaDict            = go f c
  | (Just c) <- find trg db :: Maybe CI                  = go f c
  | (Just c) <- find trg db :: Maybe ConceptChunk        = go f c
  | otherwise = error $ "Term: `" <> show trg <> "` not found in TermMap"
  where
    go :: Idea t => (NP -> Maybe String -> c) -> t -> c
    go f' c = f' (c ^. term) (getA c)
