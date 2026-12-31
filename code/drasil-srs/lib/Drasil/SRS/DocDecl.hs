-- | Document declaration types and functions for generating Software
-- Requirement Specifications.
--
-- Changes to DocSection and its subections should be reflected in the 'Creating
-- Your Project in Drasil' tutorial found on the wiki:
-- https://github.com/JacquesCarette/Drasil/wiki/Creating-Your-Project-in-Drasil
module Drasil.SRS.DocDecl (
  SRSDecl, DocSection(..), ReqrmntSec(..), ReqsSub(..), PDSub(..),
  ProblemDescription(..), SSDSec(..), SSDSub(..), SCSSub(..), SolChSpec(..),
  mkDocDesc
) where

-- Generic Haskell
import Control.Lens((^.))
import Data.List.NonEmpty (nonEmpty)

-- Generic Drasil
import Language.Drasil hiding (sec)
import Language.Drasil.Document
import Drasil.Database (HasUID(..))
import Drasil.System (systemdb)
import Drasil.SRS.SmithEtAlSRS (SmithEtAlSRS, HasSmithEtAlSRS(..))

-- Vocabulary
import Drasil.Metadata.Documentation (assumpDom, funcReqDom, goalStmtDom,
  nonFuncReqDom, likeChgDom, unlikeChgDom)

-- Other docLang
import Drasil.SRS.DocumentLanguage.Core (DocDesc)
import Drasil.SRS.DocumentLanguage.Definitions (Fields)
import Drasil.SRS.GetChunks (findAllConcInstsUnder)
import Drasil.SRS.Sections.TraceabilityMandGs (traceMatStandard)
import qualified Drasil.SRS.DocumentLanguage.Core as DL (DocSection(..), RefSec(..),
  IntroSec(..), StkhldrSec(..), GSDSec(..), SSDSec(..), SSDSub(..),
  ProblemDescription(..), PDSub(..), SolChSpec(..), SCSSub(..), ReqrmntSec(..),
  ReqsSub(..), LCsSec(..), UCsSec(..), TraceabilitySec(..), AuxConstntSec(..),
  AppndxSec(..), OffShelfSolnsSec(..), DerivationDisplay)

-- * Types

-- | A Software Requirements Specification Declaration is made up of all necessary sections ('DocSection's).
type SRSDecl = [DocSection]

-- | Contains all the different sections needed for a full SRS ('SRSDecl').
data DocSection = TableOfContents                       -- ^ Table of Contents
                | RefSec DL.RefSec                      -- ^ Reference.
                | IntroSec DL.IntroSec                  -- ^ Introduction.
                | StkhldrSec DL.StkhldrSec              -- ^ Stakeholders.
                | GSDSec DL.GSDSec                      -- ^ General System Description.
                | SSDSec SSDSec                         -- ^ Specific System Description.
                | ReqrmntSec ReqrmntSec                 -- ^ Requirements.
                | LCsSec                                -- ^ Likely Changes.
                | UCsSec                                -- ^ Unlikely Changes.
                | TraceabilitySec                       -- ^ Traceability.
                | AuxConstntSec DL.AuxConstntSec        -- ^ Auxiliary Constants.
                | Bibliography                          -- ^ Bibliography.
                | AppndxSec DL.AppndxSec                -- ^ Appendix.
                | OffShelfSolnsSec DL.OffShelfSolnsSec  -- ^ Off the Shelf Solutions.

-- | Specific System Description section (wraps 'SSDSub' subsections).
newtype SSDSec = SSDProg [SSDSub]

-- | Specific System Description subsections.
data SSDSub where
  -- | Problem description.
  SSDProblem :: ProblemDescription -> SSDSub
  -- | Solution characteristics.
  SSDSolChSpec :: SolChSpec -> SSDSub

-- | Problem Description section.
data ProblemDescription where
  PDProg :: Sentence -> [Section] -> [PDSub] -> ProblemDescription

-- | Problem Description subsections.
data PDSub where
  -- | Terms and Definitions.
  TermsAndDefs :: Concept c => Maybe Sentence -> [c] -> PDSub
  -- | Physical System Description.
  PhySysDesc :: [Sentence] -> LabelledContent -> [Contents] -> PDSub
  -- | Goals.
  Goals :: [Sentence] -> PDSub

-- | Solution Characteristics Specification section (wraps 'SCSSub' subsections).
data SolChSpec where
  SCSProg :: [SCSSub] -> SolChSpec

-- | Solution Characteristics Specification subsections.
data SCSSub where
  -- | Assumptions.
  Assumptions    :: SCSSub
  -- | Theory models.
  TMs            :: [Sentence] -> Fields  -> SCSSub
  -- | General definitions.
  GDs            :: [Sentence] -> Fields  -> DL.DerivationDisplay -> SCSSub
  -- | Data definitions.
  DDs            :: [Sentence] -> Fields  -> DL.DerivationDisplay -> SCSSub
  -- | Instance models.
  IMs            :: [Sentence] -> Fields  -> DL.DerivationDisplay -> SCSSub
  -- | Constraints.
  Constraints    :: (HasUncertainty c, Quantity c, Constrained c, HasReasVal c, MayHaveUnit c) => Sentence -> [c] -> SCSSub
  -- | Properties of a correct solution.
  CorrSolnPpties :: (Quantity c, Constrained c) => [c] -> [Contents] -> SCSSub

-- | Requirements section (wraps 'ReqsSub' subsections).
newtype ReqrmntSec = ReqsProg [ReqsSub]

-- | Requirements subsections.
data ReqsSub where
  -- | Functional requirements. 'LabelledContent' for tables.
  FReqsSub    :: [LabelledContent] -> ReqsSub
  -- | Non-Functional requirements.
  NonFReqsSub :: ReqsSub

-- * Functions

-- | Creates the document description (translates 'SRSDecl' into a more usable form for generating documents).
mkDocDesc :: SmithEtAlSRS -> SRSDecl -> DocDesc
mkDocDesc sys decl = fmap sec decl where
  isUCsSec UCsSec = True
  isUCsSec _ = False

  sec :: DocSection -> DL.DocSection
  sec TableOfContents = DL.TableOfContents
  sec (RefSec r) = DL.RefSec r
  sec (IntroSec i) = DL.IntroSec i
  sec (StkhldrSec s) = DL.StkhldrSec s
  sec (GSDSec g) = DL.GSDSec g
  sec (SSDSec (SSDProg s)) = DL.SSDSec $ DL.SSDProg $ ssdSec <$> s
  sec (ReqrmntSec (ReqsProg r)) = DL.ReqrmntSec $ DL.ReqsProg $ reqSec <$> r
  sec LCsSec = case nonEmpty (fromConcInsDB likeChgDom) of
    Nothing -> error "LCsSec was included in the SRS declaration but no likely changes were defined"
    Just xs -> DL.LCsSec $ DL.LCsProg xs
  sec UCsSec = case nonEmpty (fromConcInsDB unlikeChgDom) of
    Nothing -> error "UCsSec was included in the SRS declaration but no unlikely changes were defined"
    Just xs -> DL.UCsSec $ DL.UCsProg xs
  sec TraceabilitySec = DL.TraceabilitySec $ DL.TraceabilityProg $ traceMatStandard sys (any isUCsSec decl)
  sec (AuxConstntSec a) = DL.AuxConstntSec a
  sec Bibliography = DL.Bibliography
  sec (AppndxSec a) = DL.AppndxSec a
  sec (OffShelfSolnsSec e) = DL.OffShelfSolnsSec e

  reqSec :: ReqsSub -> DL.ReqsSub
  reqSec (FReqsSub t) = DL.FReqsSub (fromConcInsDB funcReqDom) t
  reqSec NonFReqsSub = DL.NonFReqsSub $ fromConcInsDB nonFuncReqDom

  ssdSec :: SSDSub -> DL.SSDSub
  ssdSec (SSDProblem (PDProg s ls p)) = DL.SSDProblem $ DL.PDProg s ls $ pdSub <$> p
  ssdSec (SSDSolChSpec (SCSProg scs)) = DL.SSDSolChSpec $ DL.SCSProg $ scsSub <$> scs

  pdSub :: PDSub -> DL.PDSub
  pdSub (TermsAndDefs s c) = DL.TermsAndDefs s c
  pdSub (PhySysDesc s lc c) = DL.PhySysDesc s lc c
  pdSub (Goals s) = DL.Goals s $ fromConcInsDB goalStmtDom

  scsSub :: SCSSub -> DL.SCSSub
  scsSub Assumptions = DL.Assumptions $ fromConcInsDB assumpDom
  scsSub (TMs s f)    = DL.TMs s f (sys ^. theoryModels)
  scsSub (GDs s f dd) = DL.GDs s f (sys ^. genDefns)     dd
  scsSub (DDs s f dd) = DL.DDs s f (sys ^. dataDefns)    dd
  scsSub (IMs s f dd) = DL.IMs s f (sys ^. instModels)   dd
  scsSub (Constraints s c) = DL.Constraints s c
  scsSub (CorrSolnPpties c cs) = DL.CorrSolnPpties c cs

  fromConcInsDB :: Concept c => c -> [ConceptInstance]
  fromConcInsDB c = findAllConcInstsUnder (c ^. uid) (sys ^. systemdb)
