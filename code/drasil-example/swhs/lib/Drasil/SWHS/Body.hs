module Drasil.SWHS.Body (
  mkSRS, si, charsOfReader, dataContMid, motivation, introStart,
  physSyst1, physSyst2, sysCntxtDesc, systContRespBullets,
  sysCntxtRespIntro, userChars
) where

import Drasil.Database (ChunkDB)
import Language.Drasil hiding (variable)
import Language.Drasil.Document hiding (organization)
import Drasil.SRS
import Drasil.Generator (withCommonKnowledge)
import Theory.Drasil (GenDefn, InstanceModel)
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Language.Drasil.Development as D
import qualified Drasil.NaturalLanguage.English.NounPhrase.Combinators as NP
import qualified Language.Drasil.Sentence.Combinators as S
import Drasil.System (ProjectName, projAbrvS)

import Data.Drasil.Concepts.Documentation as Doc (assumption, column,
  condition, constraint, corSol, datum, document, environment,input_, model,
  output_, physical, physics, property, quantity, software, softwareSys,
  solution, sysCont, system, user, value, variable)
import Data.Drasil.Concepts.Education (calculus, engineering)
import Data.Drasil.Concepts.Math (de, equation, ode, rightSide, unit_)
import Data.Drasil.Concepts.PhysicalProperties (materialProprty, physicalcon)
import Data.Drasil.Concepts.Physics (mechEnergy)
import Data.Drasil.Concepts.Software (program, softwarecon)
import Data.Drasil.Concepts.Theory (inModel)
import Data.Drasil.Concepts.Thermodynamics (enerSrc, heatTrans,
  htTransTheo, lawConsEnergy, thermalAnalysis, thermalConduction, thermalEnergy,
  thermocon)
import Data.Drasil.Quantities.Math (surArea, surface, uNormalVect)
import Data.Drasil.Quantities.PhysicalProperties (vol)
import Data.Drasil.Quantities.Physics (energy, force, time)
import Data.Drasil.Quantities.Thermodynamics (heatCapSpec, htFlux, latentHeat)

import Data.Drasil.People (brooks, spencerSmith, thulasi)

import Drasil.SWHS.Assumptions (assumpPIS, assumptions)
import Drasil.SWHS.Changes (likelyChgs, unlikelyChgs)
import Drasil.SWHS.Concepts (coil, con, phaseChangeMaterial,
  phsChgMtrl, sWHT, tank, tankPCM, transient, water)
import qualified Drasil.SWHS.DataDefs as SWHS (dataDefs)
import Drasil.SWHS.GenDefs (genDefs, htFluxWaterFromCoil, htFluxPCMFromWater)
import Drasil.SWHS.Goals (goals)
import Drasil.SWHS.IMods (eBalanceOnWtr, eBalanceOnPCM, heatEInWtr, heatEInPCM,
  iMods, instModIntro)
import Drasil.SWHS.LabelledContent (labelledContent, figTank, sysCntxtFig)
import Drasil.SWHS.MetaConcepts (projName, swhs)
import Drasil.SWHS.References (citations, swhsOriginal, uriReferences)
import Drasil.SWHS.Requirements (funcReqs, nfRequirements,
  verifyEnergyOutput, funcReqsTables)
import Drasil.SWHS.TMods (tMods)
import Drasil.SWHS.Unitals (coilHTC, coilSA, consTol, constrained,
  htFluxC, htFluxP, inputs, inputConstraints, outputs, pcmE, pcmECon, pcmHTC, pcmSA,
  simTime, specParamValList, symbols, tempC, tempPCM, tempPCMCon,
  tempW, tempWCon, thickness, watE, watECon)

si :: SmithEtAlSRS
si = mkSmithEtAlICO
  projName [thulasi, brooks, spencerSmith]
  [purp] [] [scope] [motivation]
  tMods genDefs SWHS.dataDefs iMods
  inputs outputs constrained specParamValList symbols
  symbMap

purp :: Sentence
purp = foldlSent_ ["investigate the effect" `S.of_` "employing",
  short phsChgMtrl, "within a", phrase sWHT]

motivation :: Sentence
motivation = foldlSent_ ["the demand" `S.is` "high for renewable",
  D.toSent (pluralNP (enerSrc `and_PS` energy)), "storage technology"]

ideaDicts :: [IdeaDict]
ideaDicts = [materialProprty, swhs]

cis :: [CI]
cis = [phsChgMtrl]

conceptChunks :: [ConceptChunk]
conceptChunks =
  thermocon <> softwarecon <> physicalcon <> con <> [mechEnergy]

symbMap :: ChunkDB
symbMap = withCommonKnowledge projName uriReferences (force : symbols) ideaDicts cis conceptChunks []
  SWHS.dataDefs insModel genDefs tMods concIns citations labelledContent'

labelledContent' :: [LabelledContent]
labelledContent' = labelledContent <> funcReqsTables

mkSRS :: SRSDecl
mkSRS = [TableOfContents,
  RefSec $ RefProg intro [
    TUnits,
    tsymb'' tSymbIntro $ TermExcept [uNormalVect],
    TAandA],
  IntroSec $
    IntroProg (introStart +:+ introStartSWHS) [extraInfoSent]
    [IPurpose (StdPurp Verbose),
     IScope scope,
     IChar [] charsOfReader [],
     IOrgSec (Just orgDocEnd)
    ],
  GSDSec $ GSDProg
    [ SysCntxt [sysCntxtDesc projName, LlC sysCntxtFig, sysCntxtRespIntro projName, systContRespBullets projName]
    , UsrChars [userChars projName]
    , SystCons [] []
    ],
  SSDSec $
    SSDProg
      [ SSDProblem $ PDProg purp []
        [ TermsAndDefs Nothing terms
        , PhySysDesc physSystParts figTank []
        , Goals goalInputs]
      , SSDSolChSpec $ SCSProg
        [ Assumptions
        , TMs [] (Label : stdFields)
        , GDs [] ([Label, Units] <> stdFields) ShowDerivation
        , DDs [] ([Label, Symbol, Units] <> stdFields) ShowDerivation
        , IMs [instModIntro] ([Label, Input, Output, InConstraints, OutConstraints] <> stdFields) ShowDerivation
        , Constraints dataConTail inputConstraints
        , CorrSolnPpties outputConstraints propsDeriv
        ]
      ],
  ReqrmntSec $ ReqsProg [
    FReqsSub funcReqsTables,
    NonFReqsSub
  ],
  LCsSec,
  UCsSec,
  TraceabilitySec,
  AuxConstntSec $ AuxConsProg specParamValList,
  Bibliography]

tSymbIntro :: [TSIntro]
tSymbIntro = [TSPurpose, SymbConvention [Lit heatTrans, Doc' swhs],
  SymbOrder, VectorUnits]

insModel :: [InstanceModel]
insModel = [eBalanceOnWtr, eBalanceOnPCM, heatEInWtr, heatEInPCM]

concIns :: [ConceptInstance]
concIns = goals <> assumptions <> likelyChgs <> unlikelyChgs <> funcReqs
  <> nfRequirements

stdFields :: Fields
stdFields = [DefiningEquation, Description Verbose IncludeUnits, Notes, Source, RefBy]

-- =================================== --
-- SOFTWARE REQUIREMENTS SPECIFICATION --
-- =================================== --

------------------------------
-- Section 2 : INTRODUCTION --
------------------------------

introStart :: Sentence
introStart = foldlSent ["Due to", foldlList Comma List (S
  <$> ["increasing costs", "diminishing availability", "negative environmental impact"]) `S.of_`
  "fossil fuels" `sC` "the demand" `S.is` "high for renewable",
  D.toSent (pluralNP (enerSrc `and_PS` energy)), "storage technology"]

introStartSWHS, extraInfoSent :: Sentence
introStartSWHS = foldlSent [atStart' swhs, sParen (short swhs),
  "incorporating", phrase phsChgMtrl, sParen (short phsChgMtrl),
  "use a renewable", phrase enerSrc `S.and_`
  "provide a novel way of storing" +:+. phrase energy, atStart' swhs,
  "incorporating", short phsChgMtrl, "improve over the traditional",
  plural swhs, "because of their smaller size. The smaller size" `S.is`
  "possible because" `S.ofThe` "ability" `S.of_` short phsChgMtrl,
  "to store", phrase thermalEnergy, "as", phrase latentHeat `sC`
  "which allows higher", phrase thermalEnergy, "storage capacity per",
  phrase unit_, "weight"]

extraInfoSent = foldlSent ["The", phrase program,
  "is based on the original, manually created version of",
  "SWHS", refS swhsOriginal]

-------------------------------
-- 2.1 : Purpose of Document --
-------------------------------
-- Purpose of Document automatically generated in IPurpose

--How to italicize words in sentence?
--How to cite?

---------------------------------
-- 2.2 : Scope of Requirements --
---------------------------------

scope :: Sentence
scope = foldlSent_ [phrase thermalAnalysis `S.of_` "a single" +:+. phrase tankPCM,
  "This entire", phrase document `S.is` "written assuming that the substances inside the",
  phrase sWHT `S.are` (phrase water `S.and_` short phsChgMtrl)]

-- There is a similar paragraph in each example, but there's a lot of specific
-- info here. Would need to abstract out the object of analysis (i.e. solar
-- water heating tank rating PCM, 2D slope composed of homogeneous soil
-- layers, glass slab and blast, or 2D bodies acted on by forces) and also
-- abstract out the overall goal of the program (i.e. predict the temperature
-- and energy histories for the water and PCM, simulate how 2D rigid bodies
-- interact with each other, predict whether the glass slab is safe to use or
-- not, etc.). If that is done, then this paragraph can also be abstracted out.

----------------------------------------------
-- 2.3 : Characteristics of Intended Reader --
----------------------------------------------

charsOfReader :: [Sentence]
charsOfReader = [charReaderHTT, charReaderDE]

charReaderHTT :: Sentence
charReaderHTT = foldlSent_ [phrase htTransTheo, "from level 3 or 4",
  "mechanical", phrase engineering]

charReaderDE :: Sentence
charReaderDE = plural de +:+ "from level 1 and 2" +:+ phrase calculus

------------------------------------
-- 2.4 : Organization of Document --
------------------------------------
orgDocEnd :: Sentence
orgDocEnd = foldlSent [D.toSent (atStartNP' (the inModel)),
  "to be solved" `S.are` "referred to as" +:+.
  foldlList Comma List (refS <$> iMods), "The", plural inModel,
  -- FIXME: short, plural ODE -- how to do that?
  "provide the", plural ode, sParen (short ode <> "s") `S.and_`
  "algebraic", plural equation, "that", phrase model +:+.
  phrase swhs, projAbrvS projName, "solves these", short ode <> "s"]

-- This paragraph is mostly general (besides program name and number of IMs),
-- but there are some differences between the examples that I'm not sure how to
-- account for. Specifically, the glass example references a Volere paper that
-- is not used for the other examples. Besides that, this paragraph could
-- probably be abstracted out with some changes (i.e. the other examples don't
-- include the last sentence, so we might not need to know the number of IMs
-- after all if we just leave that sentence out)

-- IM1 to IM4 : reference later

-- how to cite/reference?

-- If all SRS have the same basic layout, is it possible to automate
-- the sectioning? This would also improve the tediousness of declaring
-- LayoutObjs

--------------------------------------------
-- Section 3: GENERAL SYSTEM DESCRIPTION --
--------------------------------------------

--------------------------
-- 3.1 : System Context --
--------------------------

sysCntxtDesc :: ProjectName -> Contents
sysCntxtDesc pro = foldlSP [refS sysCntxtFig, "shows the" +:+.
  phrase sysCont, "A circle represents an external entity outside the",
  phrase software `sC` D.toSent (phraseNP (the user)) +:+. "in this case",
  "A rectangle represents the", phrase softwareSys, "itself" +:+.
  sParen (projAbrvS pro), "Arrows" `S.are` "used to show the", plural datum,
  "flow between the", D.toSent (phraseNP (system `andIts` environment))]

sysCntxtRespIntro :: ProjectName -> Contents
sysCntxtRespIntro pro = foldlSPCol [projAbrvS pro +:+. "is mostly self-contained",
  "The only external interaction" `S.is` "through the", phrase user +:+.
  "interface", "responsibilities" `S.the_ofTheC` D.toSent (phraseNP (user `andThe`
  system)) `S.are` "as follows"]

systContRespBullets :: ProjectName -> Contents
systContRespBullets prog = UlC $ ulcc $ Enumeration $ bulletNested
  [titleize user +: "Responsibilities", projAbrvS prog +: "Responsibilities"]
  $ bulletFlat <$> [userResp, swhsResp]

userResp :: [Sentence]
userResp = foldlSent_ <$> [
  ["Provide the", phrase input_, plural datum `S.toThe`
    phrase system `sC` "ensuring no errors" `S.inThe` plural datum, "entry"],
  ["Take care that consistent", plural unit_ `S.are` "used for",
    phrase input_, plural variable]
  ]

swhsResp :: [Sentence]
swhsResp = foldlSent_ <$> [
  ["Detect", plural datum, "type mismatch" `sC` "such as a string" `S.of_`
    "characters instead" `S.ofA` "floating point number"],
  ["Determine if the", plural input_, "satisfy the required",
    D.toSent (phraseNP (physical `and_` software)), plural constraint],
  ["Calculate the required", plural output_]
  ]

--------------------------------
-- 3.2 : User Characteristics --
--------------------------------

userChars :: ProjectName -> Contents
userChars pro = foldlSP ["The end", phrase user `S.of_` projAbrvS pro,
  "should have an understanding" `S.of_` "undergraduate Level 1 Calculus" `S.and_`
  titleize Doc.physics]

-- Some of these course names are repeated between examples, could potentially
-- be abstracted out.

------------------------------
-- 3.3 : System Constraints --
------------------------------

---------------------------------------------
-- Section 4 : SPECIFIC SYSTEM DESCRIPTION --
---------------------------------------------

-------------------------------
-- 4.1 : Problem Description --
-------------------------------

-- Introduction of Problem Description section derived from purp

-----------------------------------------
-- 4.1.1 : Terminology and Definitions --
-----------------------------------------

terms :: [ConceptChunk]
terms = [cw htFlux, phaseChangeMaterial, cw heatCapSpec, thermalConduction, transient]

-- Included heat flux and specific heat in NamedChunks even though they are
-- already in SWHSUnits

-----------------------------------------
-- 4.1.2 : Physical System Description --
-----------------------------------------

physSystParts :: [Sentence]
physSystParts = foldlSent_ <$> [physSyst1 tank water, physSyst2 coil tank htFluxC,
  [short phsChgMtrl, "suspended in" +:+. phrase tank,
  sParen (ch htFluxP +:+ "represents the" +:+. phrase htFluxP)]]

physSyst1 :: ConceptChunk -> ConceptChunk -> [Sentence]
physSyst1 ta wa = [atStart ta, "containing" +:+. phrase wa]

physSyst2 :: ConceptChunk -> ConceptChunk -> DefinedQuantityDict -> [Sentence]
physSyst2 co ta hfc = [atStart co, "at bottom of" +:+. phrase ta,
  sParen (ch hfc +:+ "represents the" +:+. phrase hfc)]

-- Structure of list would be same between examples but content is completely
-- different

-----------------------------
-- 4.1.3 : Goal Statements --
-----------------------------

goalInputs :: [Sentence]
goalInputs = [D.toSent (phraseNP (the tempC)),
  "the initial" +:+ plural condition +:+ "for the" +:+ D.toSent (phraseNP (tempW `andThe` tempPCM)),
  "the material" +:+ plural property]

-- 2 examples include this paragraph, 2 don't. The "givens" would need to be
-- abstracted out if this paragraph were to be abstracted out.

--------------------------------------------------
-- 4.2 : Solution Characteristics Specification --
--------------------------------------------------

-------------------------
-- 4.2.1 : Assumptions --
-------------------------

-- Can booktabs colored links be used? The box links completely cover nearby
-- punctuation.

--------------------------------
-- 4.2.2 : Theoretical Models --
--------------------------------

-- Theory has to be RelationChunk....
-- No way to include "Source" or "Ref. By" sections?

---------------------------------
-- 4.2.3 : General Definitions --
---------------------------------

-- SECTION 4.2.3 --
{--- General Definitions is automatically generated in solChSpecF
s4_2_3_genDefs :: [Contents]
s4_2_3_genDefs = map reldefn swhsRC

s4_2_3_deriv :: [Contents]
s4_2_3_deriv = [s4_2_3_deriv_1 rOfChng temp,
  s4_2_3_deriv_2 consThermE vol,
  s4_2_3_deriv_3,
  s4_2_3_deriv_4 gaussDiv surface vol thFluxVect uNormalVect unit_,
  s4_2_3_deriv_5,
  s4_2_3_deriv_6 vol volHtGen,
  s4_2_3_deriv_7,
  s4_2_3_deriv_8 htFluxIn htFluxOut inSA outSA density heatCapSpec
    temp vol assumption assump3 assump4 assump5 assump6,
  s4_2_3_deriv_9,
  s4_2_3_deriv_10 density mass vol,
  s4_2_3_deriv_11]-}

-- General Definitions is automatically generated

------------------------------
-- 4.2.4 : Data Definitions --
------------------------------
-----------------------------
-- 4.2.5 : Instance Models --
-----------------------------
----------------------------
-- 4.2.6 Data Constraints --
----------------------------
-- I do not think Table 2 will end up being necessary for the Drasil version
---- The info from table 2 will likely end up in table 1.
dataConTail :: Sentence
dataConTail = dataContMid +:+ dataContFooter

dataContMid :: Sentence
dataContMid = foldlSent [D.toSent (atStartNP (the column)) `S.for` D.toSent (pluralNP (combineNINI software
  constraint)), "restricts the range" `S.of_` plural input_,
  "to reasonable", plural value]

dataContFooter :: Sentence
dataContFooter = foldlSent_ $ foldlSent <$> [

  [sParen "*", "These", plural quantity, "cannot be equal to zero" `sC`
  "or there will be a divide by zero in the", phrase model],

  [sParen "+", "These", plural quantity, "cannot be zero" `sC`
  "or there would be freezing", sParen (refS assumpPIS)],

  [sParen "++", D.toSent (atStartNP' (NP.the (constraint `onThePS` surArea))),
  "are calculated by considering the", phrase surArea, "to", phrase vol +:+.
  "ratio", D.toSent (atStartNP (the assumption)) `S.is` "that the lowest ratio is 1" `S.and_`
  "the highest possible" `S.is` eS (exactDbl 2 $/ sy thickness) `sC` "where", ch thickness,
  "is the thickness of a" +:+. (quote "sheet" `S.of_` short phsChgMtrl),
   "A thin sheet has the greatest", phrase surArea,  "to", phrase vol,  "ratio"],

  [sParen "**", D.toSent (atStartNP (the constraint)), "on the maximum", phrase time,
  "at the end" `S.ofThe` "simulation" `S.is` "the total number of seconds" `S.in_` "one day"]

  ]
------------------------------
-- Data Constraint: Table 1 --
------------------------------

------------------------------
-- Data Constraint: Table 2 --
------------------------------

------------------------------
-- Data Constraint: Table 3 --
------------------------------

outputConstraints :: [ConstrConcept]
outputConstraints = [tempWCon, tempPCMCon, watECon, pcmECon] --FIXME: add "(by A11)" in Physical Constraints of `tempW` and `tempPCM`?

-- Other Notes:
---- Will there be a way to have asterisks for certain pieces of the table?

----------------------------------------------
-- 4.2.7 : Properties of A Correct Solution --
----------------------------------------------
{-Properties of a Correct Solution-}

propsDeriv :: [Contents]
propsDeriv = [
  propCorSolDeriv1 lawConsEnergy watE energy coil phsChgMtrl
                   htFluxWaterFromCoil htFluxPCMFromWater surface heatTrans,
  propCorSolDeriv2,
  propCorSolDeriv3 pcmE energy phsChgMtrl water,
  propCorSolDeriv4,
  propCorSolDeriv5 equation projName rightSide]

propCorSolDeriv1 :: (NamedIdea b, Idea e, NamedIdea h) => ConceptChunk -> b -> DefinedQuantityDict ->
  ConceptChunk -> e -> GenDefn -> GenDefn -> h -> ConceptChunk -> Contents
propCorSolDeriv1 lce ewat en co pcmat g1hfc g2hfp su ht =
  foldlSPCol [D.toSent (atStartNP (a_ corSol)), "must exhibit" +:+.
  D.toSent (phraseNP (the lce)), "This means that", D.toSent (phraseNP (the ewat)),
  "should equal the difference between the total", phrase en,
  phrase input_, "from", D.toSent (phraseNP (the co `NP.andThe`
  combineNINI en output_)), "to the" +:+. short pcmat,
  "This can be shown as an", phrase equation, "by taking",
  refS g1hfc `S.and_` refS g2hfp `sC`
  "multiplying each by their respective", phrase su,
  "area of", phrase ht `sC` "and integrating each",
  "over the", phrase simTime `sC` "as follows"]

propCorSolDeriv2 :: Contents
propCorSolDeriv2 = unlbldExpr
  (sy watE $= defint (eqSymb time) (exactDbl 0) (sy time)
  (sy coilHTC $* sy coilSA $* (sy tempC $- apply1 tempW time))
  $- defint (eqSymb time) (exactDbl 0) (sy time)
  (sy pcmHTC $* sy pcmSA $* (apply1 tempW time $-
  apply1 tempPCM time)))

propCorSolDeriv3 :: (NamedIdea a, Idea c) => a -> DefinedQuantityDict -> c -> ConceptChunk -> Contents
propCorSolDeriv3 epcm en pcmat wa =
  foldlSP_ ["In addition, the", phrase epcm, "should equal the",
  phrase en, phrase input_ `S.toThe` short pcmat,
  "from the" +:+. phrase wa, "This can be expressed as"]

propCorSolDeriv4 :: Contents
propCorSolDeriv4 = unlbldExpr
  (sy pcmE $= defint (eqSymb time) (exactDbl 0) (sy time)
  (sy pcmHTC $* sy pcmSA $* (apply1 tempW time $-
  apply1 tempPCM time)))

propCorSolDeriv5 :: Idea c => ConceptChunk -> ProjectName -> c -> Contents
propCorSolDeriv5 eq pro rs = foldlSP [titleize' eq, "(FIXME: Equation 7)"
  `S.and_` "(FIXME: Equation 8) can be used as", quote "sanity" +:+
  "checks to gain confidence in any", phrase solution,
  "computed by" +:+. projAbrvS pro, "The relative",
  "error between the results computed by", projAbrvS pro `S.and_`
  "the results calculated from the", short rs, "of these",
  plural eq, "should be less than", ch consTol, refS verifyEnergyOutput]

-- Remember to insert references in above derivation when available

------------------------------
-- Section 5 : REQUIREMENTS --
------------------------------
-----------------------------------
-- 5.1 : Functional Requirements --
-----------------------------------

---------------------------------------
-- 5.2 : Non-functional Requirements --
---------------------------------------
--------------------------------
-- Section 6 : LIKELY CHANGES --
--------------------------------

--------------------------------
-- Section 6b : UNLIKELY CHANGES --
--------------------------------

--------------------------------------------------
-- Section 7 : TRACEABILITY MATRICES AND GRAPHS --
--------------------------------------------------

------------------------
-- Traceabilty Graphs --
------------------------
------------------------------------------------
-- Section 8 : Specification Parameter Values --
------------------------------------------------
----------------------------
-- Section 9 : References --
----------------------------
