-- | Defines functions used in creating an introduction section.
module Drasil.SRS.Sections.Introduction (orgSec, introductionSection,
  purposeOfDoc, scopeOfRequirements, charIntRdrF) where

import Control.Lens ((^.))
import Data.Maybe (maybeToList)

-- Generic Drasil
import Language.Drasil
import Language.Drasil.Document hiding (organization)
import Language.Drasil.Chunk.Concept.NamedCombinators (andThe, the)
import Drasil.SRS.DocumentLanguage.Definitions(Verbosity(..))
import qualified Language.Drasil.Development as D
import qualified Language.Drasil.Sentence.Combinators as S
import Drasil.System (ProjectName, HasSystemMeta(projName), projAbrvS)

-- Vocabulary
import Drasil.Metadata.Citations (parnasClements1986, smithEtAl2007,
  smithKoothoor2016, smithLai2005, koothoor2013)
import Drasil.Metadata.Concepts.Computation (algorithm)
import Drasil.Metadata.TheoryConcepts (inModel, thModel)
import Drasil.Metadata.Documentation (assumption, characteristic, decision,
  definition, desSpec, design, designDoc, document, documentation, environment,
  goal, goalStmt, implementation, information, intReader, model, organization,
  problem, problemIntro, purpose, requirement, scope, section_, softwareDoc,
  softwareVAV, srs, systemConstraint, template, theory, user, vavPlan)
import Drasil.Metadata.Software.Products (sciCompS)

-- Other docLang
import qualified Drasil.SRS.Concepts as SRS (intro, prpsOfDoc, scpOfReq,
  charOfIR, orgOfDoc, goalStmt, thModel, inModel, sysCon)
import Drasil.SRS.DocumentLanguage.Core (IntroSub(..), PurposeDescription(..))
import Drasil.SRS.Sections.ReferenceMaterial(emptySectSentPlu, emptySectSentSing)
import Drasil.SRS.SmithEtAlSRS (SmithEtAlSRS)

-----------------------
--     Constants     --
-----------------------

-- | 'Sentence' that explains the development process of a program.
developmentProcessParagraph :: Sentence
developmentProcessParagraph = foldlSent ["This", phrase document,
  "will be used as a starting point for subsequent development",
  "phases, including writing the", D.toSent (phraseNP (desSpec `andThe` softwareVAV)) +:+.
  "plan", D.toSent $ atStartNP (the designDoc), "will show how the",
  plural requirement, "are to be realized, including", plural decision,
  "on the numerical", plural algorithm, "and programming" +:+.
  phrase environment, "The", phrase vavPlan,
  "will show the steps that will be used to increase confidence in the",
  (D.toSent (phraseNP (softwareDoc `andThe` implementation)) !.), "Although",
  "the", short srs, "fits in a series of", plural document,
  "that follow the so-called waterfall", phrase model `sC`
  "the actual development process is not constrained",
  "in any way. Even when the waterfall model is not followed, as",
  "Parnas and Clements point out", refS parnasClements1986 `sC`
  "the most logical way to present the", phrase documentation,
  "is still to", quote "fake", "a rational", phrase design,
  "process"]

-- | 'Sentence' containing the subsections of the Introduction. Takes a list of
-- IntroSub and generates a sentence listing only the subsections that exist.
introductionSubsections :: [IntroSub] -> Sentence
introductionSubsections subs =
  let subDescriptions = concatMap introSubToSentence subs
  in case subDescriptions of
    [] -> mempty
    _  -> ", " <> foldlList Comma List subDescriptions

-- | Convert an IntroSub to its description sentence for the roadmap.
introSubToSentence :: IntroSub -> [Sentence]
introSubToSentence (IPurpose _) = []  -- Purpose is already mentioned as "purpose of this document"
introSubToSentence (IScope _)   = [S.the_ofThe (phrase scope) (plural requirement)]
introSubToSentence IChar {} = [S.the_ofThe (plural characteristic) (phrase intReader)]
introSubToSentence IOrgSec {} = [S.the_ofThe (phrase organization) (phrase document)]

-------------------------
--                    --
-------------------------

-- | Constructor for the Introduction section. In order, the parameters are:
--
--     * problemIntroduction - 'Sentence' introducing the specific example problem.
--     * programDefinition  - 'SmithEtAlSRS' definition of the specific example.
--     * extraInfo          - List of extra 'Sentence's to include in the overview paragraph.
--     * introSubs          - List of IntroSub describing what subsections exist.
--     * subSections        - List of subsections for this section.
introductionSection :: Sentence -> SmithEtAlSRS -> [Sentence] -> [IntroSub] -> [Section] -> Section
introductionSection EmptyS              programDefinition extraInfo introSubs = SRS.intro
  [mkParagraph $ emptySectSentSing [problemIntro],
  overviewParagraph programDefinition extraInfo introSubs]
introductionSection problemIntroduction programDefinition extraInfo introSubs = SRS.intro
  [mkParagraph problemIntroduction, overviewParagraph programDefinition extraInfo introSubs]

-- | Constructor for the overview paragraph for the Introduction.
-- Takes the definition of the specific example being generated ('Sentence'),
-- additional information ('[Sentence]'), and the list of IntroSub to dynamically generate the roadmap.
overviewParagraph :: SmithEtAlSRS -> [Sentence] -> [IntroSub] -> Contents
overviewParagraph si extraInfo introSubs =
  let subsectionsSentence = introductionSubsections introSubs
      -- Build the sentence ending based on whether there are subsections
      endingSentence = case subsectionsSentence of
        EmptyS -> phrase document  -- No subsections, end with just "document"
        _      -> phrase document <> subsectionsSentence  -- Has subsections, add them
  in foldlSP ([ "The following", phrase section_,
     "provides an overview of the", introduceAbb srs,  "for" +:+. projAbrvS (si ^. projName)]
    <> extraInfo <>
    ["This", phrase section_, "explains the", phrase purpose, "of this", endingSentence])

-- | Constructor for Purpose of Document section that each example controls.
purpDocPara1 :: ProjectName -> Sentence
purpDocPara1 proName = foldlSent ["The primary purpose of this", phrase document, "is to",
  "record the", plural requirement, "of" +:+. projAb,
  atStart' goal `sC` plural assumption `sC` plural thModel `sC`
  plural definition `sC` "and other", phrase model, "derivation",
  phrase information, "are specified" `sC` "allowing the reader to fully",
  "understand" `S.and_` "verify the", phrase purpose `S.and_` "scientific",
  "basis of" +:+. projAb, "With the exception of",
  namedRef (SRS.sysCon [] []) (plural systemConstraint) `sC` "this",
  short srs, "will remain abstract, describing what", phrase problem,
  "is being solved, but not how to solve it"]
  where
    projAb = projAbrvS proName

-- | Constructor for Purpose of Document subsection. Takes a list of 'Sentence's that:
--
--     * Given one element: explains the purpose of the specific example.
--     * Given two elements: explains the purpose of the specific example and the development process.
--     * Otherwise: Uses the default 'developmentProcessParagraph'.
purposeOfDoc :: SmithEtAlSRS -> PurposeDescription -> Section
purposeOfDoc srd (StdPurp Succinct) = SRS.prpsOfDoc [mkParagraph $ purpDocPara1 $ srd ^. projName] []
purposeOfDoc srd (StdPurp Verbose) = SRS.prpsOfDoc [mkParagraph $ purpDocPara1 $ srd ^. projName, mkParagraph developmentProcessParagraph] []
purposeOfDoc _   (CustomPurp ss) = SRS.prpsOfDoc (UlC . ulcc . Para <$> ss) []

-- | Constructor for the Scope of Requirements subsection.
-- Takes in the main requirement for the program.
scopeOfRequirements :: Sentence -> Section
scopeOfRequirements EmptyS = SRS.scpOfReq [mkParagraph $ emptySectSentPlu [requirement]] []
scopeOfRequirements req = SRS.scpOfReq [foldlSP
  [phrase scope `S.the_ofTheC` plural requirement, "includes", req]] []

-- | Constructor for characteristics of the intended reader subsection. Takes
-- the program name ('ProjectName'), assumed knowledge ('Sentence's),
-- topic-related subjects ('Sentence's), knowledge assets ('Sentence's), and
-- references ('Section').
charIntRdrF :: ProjectName -> [Sentence] -> [Sentence] -> [Sentence] ->
  Section -> Section
charIntRdrF progName assumed topic asset r =
  SRS.charOfIR (intReaderIntro progName assumed topic asset r) []

-- | Helper that creates a paragraph. Called by 'charIntRdrF'. The parameters (in order) should be:
--
--     * program name,
--     * subjects the reader is assumed to understand,
--     * topic-related subjects that the reader should understand,
--     * subjects that would be an asset if the reader understood them,
--     * reference to User Characteristics section.
intReaderIntro :: ProjectName -> [Sentence] -> [Sentence] -> [Sentence] ->
  Section -> [Contents]
intReaderIntro _ [] [] [] _ =
  [foldlSP ["Reviewers of this", phrase documentation,
  "do not need any prerequisite knowledge"]]
intReaderIntro progName assumed topic asset sectionRef =
  [foldlSP ["Reviewers of this", phrase documentation,
  "should have an understanding of" +:+.
  foldlList Comma List (assumed <> topic), assetSent,
  D.toSent (atStartNP' (the user)) `S.of_` projAbrvS progName, "can have a lower level" `S.of_`
  "expertise, as explained" `S.in_` refS sectionRef]]
  where
    assetSent = case asset of
      [] -> EmptyS
      _  -> "It would be an asset to understand" +:+. foldlList Comma List asset

-- | Constructor for the Organization of the Document section. Parameters should
-- be an introduction ('Sentence'), a resource for a bottom up approach
-- ('NamedIdea'), reference to that resource ('Section'), and any other relevant
-- information ('Sentence').
orgSec :: NamedIdea c => c -> Section -> Maybe Sentence -> Section
orgSec b s t = SRS.orgOfDoc (orgIntro b s t) []

-- | Helper function that creates the introduction for the Organization of the
-- Document section. Parameters should be an introduction ('Sentence'), a
-- resource for a bottom up approach ('NamedIdea'), reference to that resource
-- ('Section'), and any other relevant information ('Sentence').
orgIntro :: NamedIdea c => c -> Section -> Maybe Sentence -> [Contents]
orgIntro bottom bottomSec trailingSentence =
  [ foldlSP [
      orgOfDocIntro, "The presentation follows the standard pattern of presenting" +:+.
      -- FIXME: This should be referencing specific sections, if they even
      -- exist.
      foldlList Comma List (fmap plural [goal, theory, definition] <> [plural assumption]),
      "For readers that would like a more bottom up approach" `sC`
      "they can start reading the", namedRef bottomSec (plural bottom)`S.and_`
      "trace back to find any additional information they require"
    ]
  , foldlSP_ (introS : maybeToList trailingSentence)
  ]
  where
    -- FIXME: The below abuses `SRS.goalStmt`, `SRS.thModel`, etc.
    introS = refineChain (zip
      [goalStmt, thModel, inModel]
      [SRS.goalStmt [] [], SRS.thModel [] [], SRS.inModel [] []])

orgOfDocIntro :: Sentence
orgOfDocIntro = foldlSent
  [D.toSent $ atStartNP (the organization), "of this", phrase document,
  "follows the", phrase template, "for an", short srs, "for",
  phrase sciCompS, "proposed by", foldlList Comma List $
    refS <$> [koothoor2013, smithLai2005, smithEtAl2007 , smithKoothoor2016]]
