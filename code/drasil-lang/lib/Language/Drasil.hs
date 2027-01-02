-- | The Drasil language, including expressions, chunks, sentences, references,
-- classes, datatypes, and generally useful functions. Re-exports modules to simplify external use.
module Language.Drasil (
  -- * The Drasil Expression Language
  -- | Encodes mathematical and display related expressions.

  -- ** Base Expression Language
  -- | Defines the expression types and common operators.

  -- Language.Drasil.Expr
  Expr
  , ExprC(..)
  , frac, recip_
  , square, half
  , oneHalf, oneThird
  , apply1, apply2
  , matrixRows
  , m2x2, vec2D, dgnl2x2, rowVec, columnVec, mkSet
  , Completeness, Relation

  -- ** Literals Language
  , Literal
  , LiteralC(..)

  -- ** Expression Modelling Language
  -- | Defines display-related expression functions. Used in models.

  -- Language.Drasil.ModelExpr
  , ModelExpr, ModelExprF(Spc)
  , DerivType
  , ModelExprC(..)

  -- * The Drasil Language (Information Encoding)
  -- | This is the basis of the Drasil language for encoding information.
  -- Every chunk used in Drasil is defined here, along with some classes
  -- that help us to use these chunks.

  -- ** Classes
  -- | Contains many of the classes used in Drasil, along with their methods.

  -- *** Chunk-related
  -- Language.Drasil.Symbol
  , HasSymbol(symbol)
  -- Language.Drasil.Classes
  , NamedIdea(term)
  , Idea(getA)
  , CommonIdea(abrv)
  , Definition(defn)
  , ConceptDomain(cdom)
  , Concept
  , HasSpace(typ)
  , HasUnitSymbol(usymb)
  , Quantity
  , HasReasVal(reasVal)
  , Constrained(constraints)
  , HasAdditionalNotes(getNotes)
  , IsUnit(getUnits)
  , DefiningExpr(defnExpr)
  , Express(..)
  -- ** Types
  -- | Contains helper functions and smart constructors for each type.
  -- Similar types are grouped together.

  -- *** Basic types
  -- Language.Drasil.Chunk.NamedIdea
  , IdeaDict, IdeaUIDRef, idea, idea', hideIdea, unhideIdea
  -- Language.Drasil.Chunk.CommonIdea
  , CI, commonIdea, prependAbrv

  -- *** Concepts
  -- Language.Drasil.Chunk.Concept.Core
  , ConceptChunk
  -- Language.Drasil.Chunk.Concept
  , cncpt, cncpt', cncpt'', cncpt''', cw

  -- *** Quantities and Units
  -- Language.Drasil.Chunk.Eq
  , QDefinition, fromEqnSt, fromEqnSt'
  , mkQuantDef, mkQuantDef', mkQuantDefQd
  , mkFuncDefByQ
  -- Language.Drasil.Chunk.DefinedQuantity
  , DefinedQuantityDict, quant, quant', quantAU, quantNoUnit, quantNoUnit'
  , dqdWr
  , DefinesQuantity(defLhs)
  -- Language.Drasil.Chunk.UnitDefn
  , UnitDefn(..)
  , fromUDefn
  , (^:), (/:), (*:), (*$), (/$), (^$)
  , baseUnit, derivedUnit, derivedUnitScale, derivedUnitShift
  , compoundUnit, compoundUnitScale, compoundUnitShift, compUnitDefn
  , MayHaveUnit(getUnit), unitSymbol, UnitSymbol(..)

  -- *** Constrained and Uncertain Values
  -- Language.Drasil.Constraint
  , ConstraintReason(..), Constraint(..), ConstraintE
  , physRange, sfwrRange, physElem, sfwrElem, physEqn, isPhysC, isSfwrC
  -- Language.Drasil.Chunk.Constrained
  , ConstrConcept(..)
  , constrained', constrainedWithRationale, cuc'', constrainedNRV'
  , cnstrw'
  -- Language.Drasil.ReasonableValue
  , ReasonableValue, reasonableValue, reasV, rationale
  -- Language.Drasil.Chunk.UncertainQuantity
  , UncertQ, uq, uqDirect
  -- Language.Drasil.Uncertainty
  , Uncertainty, uncty, HasUncertainty(..)
  , defaultUncrt, uncVal, uncPrec, exact

  -- Language.Drasil.Nugget.Date
  , Month(..)
  -- Language.Drasil.Nugget.People
  , People, Person, person, HasName, fullName, person', personWM
  , personWM', mononym, nameStr, rendPersLFM, rendPersLFM', rendPersLFM''
  , comparePeople

  -- * Sentences
  -- | Things like expressions and terms are displayed by using 'Sentence's.
  -- We also use 'NounPhrase's to record the proper pluralization and capitalization of terms.

  -- Language.Drasil.Sentence
  , Sentence(..), SentenceStyle(..), TermCapitalization(..), RefInfo(..), (+:+), (+:+.), (+:), (!.), capSent
  , ch, eS, eS', sC, sDash, sParen
  , sentenceTermCapW, sentenceShortCapW
  -- Language.Drasil.Sentence.Generators
  , fterms, getTandS
  -- Language.Drasil.NounPhrase
  , NounPhrase(..), NP, pn, pn', pn'', pn''', pnIrr, cn, cn', cn'', cn''', cnIP
  , cnIrr, cnIES, cnICES, cnIS, cnUM, nounPhrase, nounPhrase'
  , CapitalizationRuleG(..), CapitalizationRule, atStartNP, atStartNP'
  , npS, npP, (.-.), (.+.)
  , PluralRule(..)
  , compoundPhrase, compoundPhrase', compoundPhrase'', compoundPhrase''', compoundPhraseP1
  , titleizeNP, titleizeNP', nounPhrase'', nounPhraseSP, nounPhraseSent
  -- Language.Drasil.Development.Sentence
  , introduceAbb, introduceAbbPlrl, phrase, plural, phrasePoss, pluralPoss, atStart, atStart'
  , titleize, titleize', short

  -- * Sentence Fold-type utilities.
  -- | From "Utils.Drasil.Fold". Defines many general fold functions
  -- for use with Drasil-related types.

  -- ** Folding Options as Types
  , EnumType(..), WrapType(..), SepType(..), FoldType(..)

  -- ** Folding functions
  -- *** Sentence-related
  , foldlEnumList, foldlList, foldlSent
  , foldlSent_,foldlSentCol, foldOpts, foldNums

  -- * Symbols, Stages, Spaces
  -- | Used for rendering mathematical symbols in Drasil.

  -- Language.Drasil.Nugget.Space
  , Space(..)
  , RealInterval(..), Inclusive(..)
  , DomainDesc(..), RTopology(..), ContinuousDomainDesc, DiscreteDomainDesc
  , getActorName, getInnerSpace
  , mkFunction, Primitive
  -- Language.Drasil.Nugget.Symbol
  , Symbol
  -- Language.Drasil.UnitLang
  , USymb(US)
  -- Language.Drasil.Nugget.Stages
  , Stage(Equational,Implementation)
  -- Language.Drasil.Nugget.Symbol.Constructors
  , eqSymb, codeSymb, codeOnly, hasStageSymbol
  , sortBySymbol, sortBySymbolTuple
  , autoStage, hat, prime, circle, staged, sub, subStr, sup , unicodeConv, upperLeft, vec
  , magOf, deltaOf, smash, numeral, label, variable

  -- * Resolving UIDs
  -- Language.Drasil.Resolve
  , toSymbol, dqdsFromME, dqdsFromSent, resolveAllVars, findAllConcInstsUnder

  -- * Type Synonyms
  , ConstQDef, SimpleQDef, ModelQDef
  , PExpr

  -- * Type systems
  , TypingContext
  , TypeError
  , inferFromContext
  , Typed(..)
  , RequiresChecking(..)
  , temporaryIndent -- FIXME: Once a proper breadcrumb system is built (hopefully soon, we can remove this export.)
) where

import Prelude hiding (log, sin, cos, tan, sqrt, id, return, print, break, exp, product)


import Language.Drasil.Classes (Definition(defn), Concept, HasUnitSymbol(usymb),
  IsUnit(getUnits), CommonIdea(abrv), HasAdditionalNotes(getNotes), Constrained(constraints),
  HasReasVal(reasVal), DefiningExpr(defnExpr), Quantity)
import Language.Drasil.Nugget.Date (Month(..))
import Language.Drasil.Chunk.CommonIdea
import Language.Drasil.Chunk.Concept
import Language.Drasil.Chunk.Concept.Core (ConceptDomain(cdom))
import Language.Drasil.Chunk.Constrained
import Language.Drasil.Constraint (physRange, sfwrRange, physElem, sfwrElem, physEqn, isSfwrC, isPhysC,
  Constraint(..), ConstraintE, ConstraintReason(..))
import Language.Drasil.Chunk.DefinedQuantity
import Language.Drasil.Chunk.Eq (QDefinition, fromEqnSt,
  fromEqnSt', mkQuantDef, mkQuantDef', mkQuantDefQd,
  mkFuncDefByQ, ConstQDef, SimpleQDef, ModelQDef)
import Language.Drasil.Chunk.NamedIdea
import Language.Drasil.Chunk.UncertainQuantity
import Language.Drasil.Expr.Class (ExprC(..),
  frac, recip_, square, half, oneHalf, oneThird, apply1, apply2,
  m2x2, vec2D, dgnl2x2, rowVec, columnVec, mkSet, PExpr)
import Language.Drasil.Expr.Extract (matrixRows)
import Language.Drasil.Expr.Lang (Expr, Completeness, Relation)
import Language.Drasil.ExprClasses (Express(..))
import Language.Drasil.Expr.Literal.Class (LiteralC(..))
import Language.Drasil.Expr.Literal (Literal)
import Language.Drasil.ModelExpr.Class (ModelExprC(..))
import Language.Drasil.ModelExpr.Lang (ModelExpr, ModelExprF(Spc), DerivType)
import Language.Drasil.Nugget.Symbol (HasSymbol(symbol), Symbol)
import Language.Drasil.Nugget.Uncertainty (Uncertainty, uncty, HasUncertainty(..),
  defaultUncrt, uncVal, uncPrec, exact)
import Language.Drasil.NaturalLanguage.English.NounPhrase
import Language.Drasil.ReasonableValue (ReasonableValue, rationale, reasV, reasonableValue)
import Language.Drasil.Resolve (toSymbol, dqdsFromME, dqdsFromSent, resolveAllVars, findAllConcInstsUnder)
import Language.Drasil.Nugget.Space (Space(..),
  getActorName, getInnerSpace, HasSpace(..), mkFunction, Primitive)
import Language.Drasil.Nugget.Intervals (RealInterval(..), Inclusive(..))
import Language.Drasil.Nugget.Domains (RTopology(..), DomainDesc(..), ContinuousDomainDesc, DiscreteDomainDesc)
import Language.Drasil.Sentence (Sentence(..), SentenceStyle(..), TermCapitalization(..), RefInfo(..), (+:+),
  (+:+.), (+:), (!.), capSent, ch, eS, eS', sC, sDash, sParen,
  sentenceTermCapW, sentenceShortCapW)
import Language.Drasil.Sentence.Fold
import Language.Drasil.Sentence.Generators (fterms, getTandS)
import Language.Drasil.Nugget.Symbol.Constructors (eqSymb, codeSymb, codeOnly, hasStageSymbol,
  autoStage, hat, prime, circle, staged, sub, subStr, sup, unicodeConv, upperLeft, vec,
  magOf, deltaOf, smash, numeral, label, variable, sortBySymbol, sortBySymbolTuple)
import Language.Drasil.Nugget.Stages (Stage(..))
import Language.Drasil.Nugget.People (People, Person, person, HasName(..),
  person', personWM, personWM', mononym, fullName, nameStr, rendPersLFM,
  rendPersLFM', rendPersLFM'', comparePeople)

import Language.Drasil.UnitLang (USymb(US), UnitSymbol(..))
import Language.Drasil.WellTyped (RequiresChecking(..), Typed(..), TypingContext,
  TypeError, inferFromContext, temporaryIndent)

import Language.Drasil.Development.Sentence -- are these really development?
import Language.Drasil.Chunk.UnitDefn (UnitDefn(..)
  , fromUDefn
  , (^:), (/:), (*:), (*$), (/$),(^$)
  , baseUnit, derivedUnit, derivedUnitScale, derivedUnitShift
  , compoundUnit, compoundUnitScale, compoundUnitShift, compUnitDefn
  , MayHaveUnit(getUnit), unitSymbol)
