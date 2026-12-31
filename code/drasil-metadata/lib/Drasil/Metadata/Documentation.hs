module Drasil.Metadata.Documentation
  ( abbAcc, abbreviation, acronym, appendix, assumption, assumpDom, caseProb
  , charOfIR, characteristic, chgProbDom
  , client, code, column, component, consVals
  , constraint, content, context, corSol, customer, datum, datumConstraint
  , decision , definition, dependency, description, desSpec, design, designDoc
  , document, documentation, endUser
  , element, environment, example, form, full, fullForm
  , functional, functionalRequirement, funcReqDom, general, generalSystemDescription
  , goal, goalStmt, goalStmtDom, guide
  , implementation, inDatumConstraint, individual, indPRCase
  , information, input_, interface, interest, introduction, intReader, item
  , learnObj, likelyChg, likeChgDom, limitation, mg, mis, model, module_, moduleInterface
  , nonfunctional, nonfunctionalRequirement, nonFuncReqDom
  , notebook, offShelf, offShelfSolution, organization, orgOfDoc, output_
  , outDatumConstraint
  , physical, physSyst, physicalConstraint, physicalSystem, plan, product_
  , productUC, prodUCTable
  , problem, problemDescription, problemIntro, project, property, propOfCorSol
  , prpsOfDoc, purpose, quantity, reference, refBy, refName, refMat
  , requirement, reqDom, reqInput, review, scope, scpOfTheProj, scpOfReq, section_, sec
  , software, softwareConstraint, softwareDoc, softwareReq, softwareVAV
  , solution, solutionCharSpec
  , solutionCharacteristic
  , specific, specification, specificsystemdescription, srs, srsDom, stakeholder
  , statement, summary, symbol_, system, systemConstraint, sysCont, systemdescription
  , table_, tAuxConsts, template, term_
  , terminology, termAndDef, theory, tOfCont, tOfSymb, tOfUnit, traceyGraph, traceyMandG
  , traceyMatrix, typUnc, uncertainty
  , unlikelyChg, unlikeChgDom, useCase, user, userCharacteristic
  , value, variable, vav, vavPlan, validation, verification
  )
  where

-- General Haskell
import Control.Lens ((^.))

-- General Drasil
import Language.Drasil (CI, NP, IdeaDict, cn, cn', cnIES, cnICES, cnUM,
  commonIdea, fterms, compoundPhrase, compoundPhraseP1, titleizeNP',
  term, ConceptChunk, cncpt, idea', cncpt''', cncpt'')
import Language.Drasil.Chunk.Concept.NamedCombinators
  (combineNINI, compoundNC, compoundNCPP, of_, of_PS, ofAPS, of_NINP, theGen
  , compoundNCPSPP, and_, and_TGen, and_PP)
import Language.Drasil.Development (NPStruct)
--
-- Vocabulary
import Drasil.Metadata.Concepts.Math (graph, unit_)
import Drasil.Metadata.Domains (documentc, softEng)

softReqSpec :: NP
softReqSpec = fterms compoundPhraseP1 softwareReq specification

abbAcc, abbreviation, acronym, appendix, caseProb,
  characteristic, charOfIR, client, code, column, component,
  consVals, constraint, content, context, corSol, customer, datum, decision,
  definition, dependency, description, design, document, documentation,
  endUser, element, environment, example, form, full,
  functional, general, goal, guide, implementation,
  inDatumConstraint, individual, information, input_, interface, interest,
  introduction, intReader, item, limitation, model, module_,
  nonfunctional, outDatumConstraint,
  offShelf, organization, orgOfDoc, output_,
  physical, plan, project, product_, problem, property, propOfCorSol, prpsOfDoc, purpose,
  quantity, reference, refMat, reqInput, review,
  scope, scpOfReq, section_, software, solution, specific,
  specification, stakeholder, statement, summary, symbol_, system, table_, tAuxConsts,
  template, term_, terminology, termAndDef, theory,
  tOfCont, tOfSymb, tOfUnit, traceyGraph, traceyMatrix,
  uncertainty, useCase, user, validation, value, variable, vav, verification :: IdeaDict

abbAcc          = idea' "TAbbAcc"        (abbreviation `and_PP` acronym)
abbreviation    = idea' "abbreviation"   (cn'    "abbreviation"       )
acronym         = idea' "acronym"        (cn'    "acronym"            )
appendix        = idea' "appendix"       (cnICES "appendix"           )
caseProb        = idea' "caseProb"       (cn' "case problem")
characteristic  = idea' "characteristic" (cn'    "characteristic"     )
charOfIR        = idea' "charOfIR"       (characteristic `of_PS` intReader)
client          = idea' "client"         (cn'    "client"             )
code            = idea' "code"           (cn     "code"               )
column          = idea' "column"         (cn'    "column"             ) --general enough to be in Documentation?
component       = idea' "component"      (cn'    "component"          )
constraint      = idea' "constraint"     (cn'    "constraint"         )
consVals        = idea' "consVals"       (cn "values of auxiliary constants")
content         = idea' "content"        (cn'    "content"            )
context         = idea' "context"        (cn'    "context"            )
corSol          = idea' "corSol"         (cn' "correct solution")
customer        = idea' "customer"       (cn'    "customer"           )
datum           = idea' "datum"          (cnUM   "datum"              )
decision        = idea' "decision"       (cn'    "decision"           )
definition      = idea' "definition"     (cn'    "definition"         )
dependency      = idea' "dependency"     (cnIES  "dependency"         )
description     = idea' "description"    (cn'    "description"        )
design          = idea' "design"         (cn'    "design"             )
document        = idea' "document"       (cn'    "document"           )
documentation   = idea' "documentation"  (cn'    "documentation"      )
endUser         = idea' "end user"       (cn'    "end user"           )
element         = idea' "element"        (cn'    "element"            )
environment     = idea' "environment"    (cn'    "environment"        ) -- Is this term in the right spot?
example         = idea' "example"        (cn'    "example"            )
form            = idea' "form"           (cn'    "form"               )
full            = idea' "full"           (cn'    "full"               ) --FIXME: Adjective
functional      = idea' "functional"     (cn'    "functional"         ) --FIXME: Adjective
general         = idea' "general"        (cn'    "general"            ) --FIXME: Adjective
goal            = idea' "goal"           (cn'    "goal"               )
guide           = idea' "guide"          (cn'    "guide"              )
implementation  = idea' "implementation" (cn'    "implementation"     )
inDatumConstraint   = idea' "InDataConstraints"  (cn' "input data constraint")
individual      = idea' "individual"     (cn'    "individual"         )
information     = idea' "information"    (cn     "information"        )
input_          = idea' "input"          (cn'    "input"              )
interest        = idea' "interest"       (cn'    "interest"           )
interface       = idea' "interface"      (cn'    "interface"          )
intReader       = idea' "intReader"      (cn'    "intended reader"    )
introduction    = idea' "introduction"   (cn'    "introduction"       )
item            = idea' "item"           (cn'    "item"               )
limitation      = idea' "limitation"     (cn'    "limitation"         )
model           = idea' "model"          (cn'    "model"              )
module_         = idea' "module"         (cn'    "module"             )
nonfunctional   = idea' ( "non-functional") (cn'    "non-functional"     ) --FIXME: Adjective
offShelf        = idea' ( "Off-the-Shelf")  (cn'    "Off-the-Shelf"      )
organization    = idea' "organization"   (cn'    "organization"       )
orgOfDoc        = idea' "orgOfDoc"       (organization `of_` document)
output_         = idea' "output"         (cn'    "output"             )
outDatumConstraint  = idea' "OutDataConstraints" (cn' "output data constraint")
physical        = idea' "physical"       (cn'    "physical"           ) --FIXME: Adjective
plan            = idea' "plan"           (cn'    "plan"               )
product_        = idea' "product"        (cn'    "product"            )
problem         = idea' "problem"        (cn'    "problem"            )
project         = idea' "project"        (cn'    "project"            )
property        = idea' "property"       (cnIES  "property"           )
propOfCorSol    = idea' "propOfCorSol"   (property `ofAPS` corSol     )
prpsOfDoc       = idea' "prpsOfDoc"      (purpose `of_` document      )
purpose         = idea' "purpose"        (cn'    "purpose"            )
quantity        = idea' "quantity"       (cnIES  "quantity"           ) --general enough to be in documentaion.hs?
reference       = idea' "reference"      (cn'    "reference"          )
refMat          = idea' "refMat"         (cn' "reference material"    )
reqInput        = idea' "ReqInputs"      (cn' "required input"        )
review          = idea' "review"         (cn'    "review"             )
scope           = idea' "scope"          (cn'    "scope"              )
scpOfReq        = idea' "scpOfReq"       (scope `of_` requirement     )
section_        = idea' "section"        (cn'    "section"            )
software        = idea' "software"       (cn     "software"           )
solution        = idea' "solution"       (cn'    "solution"           )
specific        = idea' "specific"       (cn'    "specific"           ) --FIXME: Adjective
specification   = idea' "specification"  (cn'    "specification"      )
stakeholder     = idea' "stakeholder"    (cn'    "stakeholder"        )
statement       = idea' "statement"      (cn'    "statement"          )
summary         = idea' "summary"        (cnIES  "summary"            )
symbol_         = idea' "symbol"         (cn'    "symbol"             )
system          = idea' "system"         (cn'    "system"             )
table_          = idea' "table"          (cn'    "table"              )
tAuxConsts      = idea' "TAuxConsts"     (cn' "auxiliary constant")
template        = idea' "template"       (cn'    "template"           )
term_           = idea' "term"           (cn'    "term"               )
terminology     = idea' "terminology"    (cnIES  "terminology"        )
termAndDef      = idea' "termAndDef"     (terminology `and_` definition)
theory          = idea' "theory"         (cnIES  "theory"             )
tOfCont         = idea' "tOfCont"        (table_ `of_` content)
tOfSymb         = idea' "tOfSymb"        (table_ `of_` symbol_)
tOfUnit         = idea' "tOfUnit"        (table_ `of_` unit_)
traceyGraph     = idea' "traceyGraph"    (cn'    "traceability graph" )
traceyMatrix    = idea' "traceyMatrix"   (cnICES "traceability matrix")
uncertainty     = idea' "uncertainty"    (cnIES  "uncertainty"        )
useCase         = idea' "useCase"        (cn'    "use case"           )
user            = idea' "user"           (cn'    "user"               )
validation      = idea' "validation"     (cn'    "validation"         )
value           = idea' "value"          (cn'    "value"              )
variable        = idea' "variable"       (cn'    "variable"           )
vav             = idea' "vav"            (verification `and_` validation)
verification    = idea' "verification"   (cn'    "verification"       )

datumConstraint, designDoc, fullForm, functionalRequirement,
  generalSystemDescription, indPRCase, moduleInterface,
  nonfunctionalRequirement, offShelfSolution, physicalConstraint,
  physicalSystem, problemDescription, problemIntro,
  productUC, prodUCTable, softwareReq, solutionCharacteristic, solutionCharSpec,
  softwareConstraint, softwareDoc, softwareVAV,
  specificsystemdescription, sysCont, systemConstraint, systemdescription,
  userCharacteristic, vavPlan :: IdeaDict
datumConstraint              = compoundNCPP datum constraint
designDoc                    = compoundNC design document
fullForm                     = compoundNC full form
functionalRequirement        = compoundNC functional requirement
generalSystemDescription     = compoundNC general systemdescription
indPRCase                    = compoundNC individual productUC
moduleInterface              = compoundNC module_ interface
nonfunctionalRequirement     = compoundNC nonfunctional requirement
offShelfSolution             = compoundNC offShelf solution
problemDescription           = compoundNC problem description
problemIntro                 = compoundNC problem introduction
prodUCTable                  = compoundNC productUC table_
productUC                    = compoundNC product_ useCase
physicalConstraint           = compoundNC physical constraint
physicalSystem               = compoundNC physical system
softwareConstraint           = compoundNC software constraint
softwareDoc                  = compoundNC software documentation
softwareReq                  = compoundNCPP software requirement
softwareVAV                  = compoundNC software vav
solutionCharSpec             = compoundNCPSPP solutionCharacteristic specification
solutionCharacteristic       = compoundNC solution characteristic
specificsystemdescription    = compoundNC specific systemdescription
sysCont                      = compoundNC system context
systemConstraint             = compoundNC system constraint
systemdescription            = compoundNC system description
userCharacteristic           = compoundNC user characteristic
vavPlan                      = compoundNC vav plan

traceyMandG :: IdeaDict
traceyMandG         = idea' "traceyMandG"        (and_TGen (\t -> titleizeNP' (t ^. term)) (\t -> titleizeNP' (t ^. term)) traceyMatrix graph)

-- * Domains

-- | Root SRS Domain.
srsDom :: ConceptChunk
srsDom = cncpt''' "srsDom" (srs ^. term) "srs"

assumpDom, chgProbDom, funcReqDom, goalStmtDom, likeChgDom,
  nonFuncReqDom, reqDom, unlikeChgDom :: ConceptChunk
assumpDom     = cncpt''  "assumpDom"     (assumption ^. term)               mempty "A"
chgProbDom    = cncpt''' "chgProbDom"    (cn' "change")                     mempty
goalStmtDom   = cncpt''  "goalStmtDom"   (goalStmt ^. term)                 mempty "GS"
reqDom        = cncpt''  "reqDom"        (requirement ^. term)              mempty "R"
funcReqDom    = cncpt    "funcReqDom"    (functionalRequirement ^. term)    mempty "FR"  reqDom
nonFuncReqDom = cncpt    "nonFuncReqDom" (nonfunctionalRequirement ^. term) mempty "NFR" reqDom
likeChgDom    = cncpt    "likeChgDom"    (likelyChg ^. term)                mempty "LC"  chgProbDom
unlikeChgDom  = cncpt    "unlikeChgDom"  (unlikelyChg ^. term)              mempty "UC"  chgProbDom

-- FIXME: Some of the below are duplicated knowledge of the above (above preferred). None should be CIs, too.

assumption, desSpec, goalStmt, learnObj, likelyChg, mg, mis, notebook, physSyst,
  refBy, refName, requirement, sec, srs, typUnc, unlikelyChg :: CI
assumption  = commonIdea "assumption"  (cn' "assumption")                                    "A"       [softEng]
desSpec     = commonIdea "desSpec"     (combineNINI design specification)                    "DS"      [softEng]
goalStmt    = commonIdea "goalStmt"    (combineNINI goal statement)                          "GS"      [softEng]
learnObj    = commonIdea "learnObj"    (cn' "learning objective")                            "LO"      [documentc]
likelyChg   = commonIdea "likelyChg"   (cn' "likely change")                                 "LC"      [softEng]
physSyst    = commonIdea "physSyst"    (combineNINI physicalSystem description)              "PS"      [softEng]
mg          = commonIdea "mg"          (fterms compoundPhrase module_ guide)                 "MG"      [softEng]
mis         = commonIdea "mis"         (fterms compoundPhrase moduleInterface specification) "MIS"     [softEng]
notebook    = commonIdea "notebook"    (cn' "notebook")                                      "NB"      [softEng]
refBy       = commonIdea "refBy"       (cn  "referenced by")                                 "RefBy"   [documentc]
refName     = commonIdea "refName"     (cn' "reference name")                                "Refname" [documentc]
requirement = commonIdea "requirement" (cn' "requirement")                                   "R"       [softEng]
sec         = commonIdea "section"     (cn' "section")                                       "Sec"     [documentc]
srs         = commonIdea "srs"         softReqSpec                                           "SRS"     [softEng]
typUnc      = commonIdea "typUnc"      (cn' "typical uncertainty")                           "Uncert." [softEng]
unlikelyChg = commonIdea "unlikelyChg" (cn' "unlikely change")                               "UC"      [softEng]

scpOfTheProj :: (IdeaDict -> NPStruct) -> IdeaDict
scpOfTheProj oper = idea' "scpOfTheProj" (scope `of_NINP` theGen oper project) -- reasonable hack?
