module Drasil.Generator.CommonKnowledge (
  -- * Common Background Knowledge for Drasil's Science-focused Case Studies
  withCommonKnowledge
) where

import Drasil.Database (empty, ChunkDB, insertAllOutOfOrder13, insert)
import Language.Drasil (IdeaDict, ConceptChunk, DefinedQuantityDict,
  UnitDefn, CI)
import Language.Drasil.Document (ConceptInstance, LabelledContent, Reference,
  Section, Citation)
import Data.Drasil.Citations (cartesianWiki, lineSource, pointSource,
  smithEtAl2007, smithLai2005, smithKoothoor2016, koothoor2013)
import Data.Drasil.Concepts.Documentation (doccon, doccon', srsDomains)
import Data.Drasil.Software.Products (prodtcon)
import Data.Drasil.Concepts.Education (educon)
import Data.Drasil.Concepts.Computation (compcon, algorithm)
import Data.Drasil.Concepts.Software (errMsg, program)
import Data.Drasil.Concepts.Math (mathcon, mathcon')
import Data.Drasil.Concepts.Physics (physicCon')
import Data.Drasil.SI_Units (siUnits)
import Data.Drasil.Units.PhysicalProperties (physicalPropertyUnits)
import Data.Drasil.Units.Physics (physicsUnits)
import Data.Drasil.Units.SolidMechanics (solidMechanicsUnits)
import Data.Drasil.Units.Thermodynamics (thermoUnits)
import Data.Drasil.Units.SolidMechanics (solidMechanicsUnits)
import qualified Drasil.SRS.DummyChunks as SRS
import Theory.Drasil (DataDefinition, InstanceModel, TheoryModel, GenDefn)
import Language.Drasil.Code (codeDQDs)
import Drasil.Metadata.Domains (compScience, softEng, mathematics, progLanguage, civilEng,
  materialEng, documentc, knowledgemng)
import Drasil.System (ProjectName)

-- | Create a `ChunkDB` containing background knowledge common to all of
-- Drasil's existing case studies. This means knowledge related to the
-- SmithEtAl-esque SRS, mathematics, physics, general science, basic software,
-- and general documentation.
withCommonKnowledge :: ProjectName -> [Reference] -> [DefinedQuantityDict] ->
    [IdeaDict] -> [CI] -> [ConceptChunk] -> [UnitDefn] -> [DataDefinition] ->
    [InstanceModel] -> [GenDefn] -> [TheoryModel] -> [ConceptInstance] ->
    [Citation] -> [LabelledContent] -> ChunkDB
withCommonKnowledge projN = insertAllOutOfOrder13 (insert projN basisCDB)

-- | The 'basis' chunk database to all of Drasil's case studies, containing
-- common background knowledge, including that related to the SRS, mathematics,
-- physics, general science, basic software, and general documentation.
basisCDB :: ChunkDB
basisCDB = insertAllOutOfOrder13 empty
  basisExternalLinks basisSymbols basisIdeaDicts basisCIs
  basisConceptChunks basisUnits basisDDs basisIMs basisGDs
  basisTMs basisSections basisCitations basisLCs

basisExternalLinks :: [Reference]
basisExternalLinks = []

basisDDs :: [DataDefinition]
basisDDs = []

basisIMs :: [InstanceModel]
basisIMs = []

basisGDs :: [GenDefn]
basisGDs = []

basisTMs :: [TheoryModel]
basisTMs = []

basisUnits :: [UnitDefn]
basisUnits = physicalPropertyUnits <> physicsUnits <> solidMechanicsUnits
  <> thermoUnits <> siUnits

basisSections :: [Section]
basisSections = SRS.sections

basisLCs :: [LabelledContent]
basisLCs = SRS.tables

basisSymbols :: [DefinedQuantityDict]
basisSymbols =
  -- | DefinedQuantityDicts
  --  * codeDQDs - A list of DefinedQuantityDicts that are used for general
  --               code generation in all case studies
  codeDQDs

-- | The basic idea dicts that are used to construct the basis chunk database.
-- Every chunk added here is added to every new chunk database created that uses
--  the cdb constructor. This ensures that the information in these idea dicts
--  is always available in the chunk database.
basisIdeaDicts :: [IdeaDict]
basisIdeaDicts =
  -- | Actual IdeaDicts
  --  * doccon - General documentation related IdeaDicts. Included in the basis
  --             as it is data which all the cases studies use and is not specific
  --             to a particular case study.
  --  * prodtcon - A list of a few IdeaDicts that are terms related to software products.
  --              This is included in the basis as it can be used to describe
  --              any software, which each of the case study examples produce.
  --              For example, one of the chunks, `sciCompS`, can be used to describe
  --              all of the software that Drasil generates, since it is all scientific
  --              computing software.
  --  * educon - IdeaDict chunks with information about education. Included in the basis
  --            as each case study should provide information about the expected users,
  --            which usually means describing the expected education level in related
  --            fields.
  --  * compcon - Computing related IdeaDicts. Since all of the case studies are
  --              concerned with software, this is included in the basis as the
  --              computing chunks are relevant to all of them.
  doccon <> prodtcon <> educon <> compcon <> [compScience, softEng, mathematics, progLanguage, civilEng, materialEng, documentc, knowledgemng]

basisCIs :: [CI]
basisCIs =
  --  * doccon' - A list of CommonIdeas that are added for the same purpose as `doccon`.
  --  * mathcon' - Math-related CommonIdeas.
  --  * physicCon' - Physics-related CommonIdeas (1D, 2D, 3D).
  concat [doccon', mathcon', physicCon']

basisConceptChunks :: [ConceptChunk]
basisConceptChunks =
  -- | ConceptChunks
  --  * algorithm - A concept chunk that describes algorithms. This is included in the
  --                basis as algorithms are a commonly used concept in the case studies.
  --                but did not fit into the other lists
  --  * errMsg - Concept chunk defining an error message. Error messages are common in
  --             any software, so this is included in the basis.
  --  * program - A concept chunk defining a computer program. This is included
  --              in the basis as all of the case studies are concerned with software.
  --  * srsDomains - SRS related concepts. These are included in the basis as every
  --                 case study should have a generated SRS, and these concepts would
  --                 be needed for that.
  --  * mathcon - Math concepts. Math is widespread throughout all of the case studies
  --              and scientific computing software in general, so it is included
  --              in the basis.
  [algorithm, errMsg, program] <> srsDomains <> mathcon

basisCitations :: [Citation]
basisCitations = [cartesianWiki, lineSource, pointSource,
  smithEtAl2007, smithLai2005, smithKoothoor2016, koothoor2013]
