{-# LANGUAGE TemplateHaskell #-}
-- | Defines chunk types for use in code generation.
module Drasil.Code.CodeVar (
  CodeIdea(..), DefiningCodeExpr(..), VarOrFunc(..), CodeChunk(..), qc,
  CodeVarChunk(..), ccv, obv, CodeFuncChunk(..),  ccf,
  funcPrefix, listToArray, ccObjVar, quantvar, quantfunc,
  -- * Constructors
  implVar, implVar', implVarAU
) where

import Control.Lens ((^.), view, makeLenses, Lens')

import Drasil.Database (HasUID(uid), UID, (+++), declareHasChunkRefs, Generically(..))
import Language.Drasil (DefinedQuantityDict, dqdWr, quantAU, quantNoUnit',
  MayHaveUnit(getUnit), UnitDefn, Quantity, Idea(getA), NamedIdea(..), Concept,
  Definition(defn), NP, HasSpace(..), Space(..), Stage(..), HasSymbol(symbol),
  Sentence(S))
import Language.Drasil.Display (Symbol(Empty))

import Drasil.Code.Classes (Callable)
import Drasil.Code.CodeExpr.Lang (CodeExpr)
import Drasil.Code.Printers.Plain (oneLineCodeSymbolDoc)

-- | A 'CodeIdea' must include some code and its name.
class CodeIdea c where
  -- | Name of the idea.
  codeName  :: c -> String
  -- | Code chunk associated with the idea.
  codeChunk :: c -> CodeChunk

-- | A 'DefiningCodeExpr' must have it's underlying chunk
--   defined in the CodeExpr language.
class CodeIdea c => DefiningCodeExpr c where
  codeExpr  :: Lens' c CodeExpr

-- | Used when a function name needs to be distinguishable from a variable name.
funcPrefix :: String
funcPrefix = "func_"

-- | Details if a piece of code is meant to be a variable or a function.
data VarOrFunc = Var | Func

-- | Basic chunk representation in the code generation context.
-- Contains a DefinedQuantityDict and the kind of code (variable or function).
data CodeChunk = CodeC { _qc  :: DefinedQuantityDict
                       , kind :: VarOrFunc  -- TODO: Jason: Once we have function spaces, I believe we won't need to store this
                       }
makeLenses ''CodeChunk
declareHasChunkRefs ''VarOrFunc
declareHasChunkRefs ''CodeChunk

-- | Finds the 'UID' of the 'DefinedQuantityDict' used to make the 'CodeChunk'.
instance HasUID        CodeChunk where uid = qc . uid
-- | Finds the term ('NP') of the 'DefinedQuantityDict' used to make the 'CodeChunk'.
instance NamedIdea     CodeChunk where term = qc . term
-- | Finds the idea contained in the 'DefinedQuantityDict' used to make the 'CodeChunk'.
instance Idea          CodeChunk where getA = getA . view qc
-- | Finds the Definition contained in the 'DefinedQuantityDict' used to make the CodeChunk
instance Definition    CodeChunk where defn = qc . defn

-- | Finds the 'Space' of the 'DefinedQuantityDict' used to make the 'CodeChunk'.
instance HasSpace      CodeChunk where typ = qc . typ
-- | Finds the 'Stage' dependent 'Symbol' of the 'DefinedQuantityDict' used to make the 'CodeChunk'.
instance HasSymbol     CodeChunk Stage where symbol = symbol . view qc
-- | Equal if 'UID's are equal.
instance Eq            CodeChunk where c1 == c2 = (c1 ^. uid) == (c2 ^. uid)
-- | Finds the units of the 'DefinedQuantityDict' used to make the 'CodeChunk'.
instance MayHaveUnit   CodeChunk where getUnit = getUnit . view qc
-- | Finds the code name of a 'CodeChunk'.
instance CodeIdea      CodeChunk where
  codeName = oneLineCodeSymbolDoc . view qc
  codeChunk = id

-- | Chunk representing a variable. The @obv@ field represents the object containing
-- this variable, if it is an object field.
data CodeVarChunk = CodeVC {_ccv :: CodeChunk,
                            _obv :: Maybe CodeChunk}
makeLenses ''CodeVarChunk
declareHasChunkRefs ''CodeVarChunk

-- | Finds the 'UID' of the 'CodeChunk' used to make the 'CodeVarChunk'.
instance HasUID        CodeVarChunk where uid = ccv . uid
-- | Finds the term ('NP') of the 'CodeChunk' used to make the 'CodeVarChunk'.
instance NamedIdea     CodeVarChunk where term = ccv . term
-- | Finds the idea contained in the 'CodeChunk' used to make the 'CodeVarChunk'.
instance Idea          CodeVarChunk where getA = getA . view ccv

instance Definition    CodeVarChunk where defn = ccv . defn

-- | Finds the 'Space' of the 'CodeChunk' used to make the 'CodeVarChunk'.
instance HasSpace      CodeVarChunk where typ = ccv . typ
-- | Finds the 'Stage' dependent 'Symbol' of the 'CodeChunk' used to make the 'CodeVarChunk'.
instance HasSymbol     CodeVarChunk Stage where symbol = symbol . view ccv
-- | Equal if 'UID's are equal.
instance Eq            CodeVarChunk where c1 == c2 = (c1 ^. uid) == (c2 ^. uid)
-- | Finds the units of the 'CodeChunk' used to make the 'CodeVarChunk'.
instance MayHaveUnit   CodeVarChunk where getUnit = getUnit . view ccv
-- | Finds the code name and 'CodeChunk' within a 'CodeVarChunk'.
instance CodeIdea      CodeVarChunk where
  codeName = codeName . view ccv
  codeChunk c = CodeC (view qc $ view ccv c) Var

-- | Construct a 'CodeVarChunk' from a 'Quantity'.
quantvar :: (Quantity c, MayHaveUnit c, Concept c) => c -> CodeVarChunk
quantvar c = CodeVC (CodeC (dqdWr c) Var) Nothing

-- | Combine an Object-type 'CodeChunk' with another 'CodeChunk' to create a new
-- 'CodeChunk' which represents a field of the first. ex. @ccObjVar obj f = obj.f@.
ccObjVar :: CodeVarChunk -> CodeVarChunk -> CodeVarChunk
ccObjVar c1 c2 = checkObj (c1 ^. typ)
  where checkObj (Actor _) = CodeVC (codeChunk c2) (Just $ codeChunk c1)
        checkObj _ = error "First CodeChunk passed to ccObjVar must have Actor space"

-- | Chunk representing a function.
newtype CodeFuncChunk = CodeFC {_ccf :: CodeChunk}
makeLenses ''CodeFuncChunk
declareHasChunkRefs ''CodeFuncChunk

-- | Finds the 'UID' of the 'CodeChunk' used to make the 'CodeFuncChunk'.
instance HasUID        CodeFuncChunk where uid = ccf . uid
-- | Finds the term ('NP') of the 'CodeChunk' used to make the 'CodeFuncChunk'.
instance NamedIdea     CodeFuncChunk where term = ccf . term
-- | Finds the idea contained in the 'CodeChunk' used to make the 'CodeFuncChunk'.
instance Idea          CodeFuncChunk where getA = getA . view ccf
-- | Finds the Definition of the 'CodeChunk' used to make the 'CodeFuncChunk'
instance Definition    CodeFuncChunk where defn = ccf . defn
-- | Finds the 'Space' of the 'CodeChunk' used to make the 'CodeFuncChunk'.
instance HasSpace      CodeFuncChunk where typ = ccf . typ
-- | Finds the 'Stage' dependent 'Symbol' of the 'CodeChunk' used to make the 'CodeFuncChunk'.
instance HasSymbol     CodeFuncChunk Stage where symbol = symbol . view ccf
-- | Functions are Callable.
instance Callable      CodeFuncChunk
-- | Equal if 'UID's are equal.
instance Eq            CodeFuncChunk where c1 == c2 = (c1 ^. uid) == (c2 ^. uid)
-- | Finds the units of the 'CodeChunk' used to make the 'CodeFuncChunk'.
instance MayHaveUnit   CodeFuncChunk where getUnit = getUnit . view ccf
-- | Finds the code name and 'CodeChunk' within a 'CodeFuncChunk'.
instance CodeIdea      CodeFuncChunk where
  codeName = codeName . view ccf
  codeChunk c = CodeC (view qc $ view ccf c) Func

-- | Construct a 'CodeFuncChunk' from a 'Quantity'.
quantfunc :: (Quantity c, MayHaveUnit c, Concept c) => c -> CodeFuncChunk
quantfunc c = CodeFC $ CodeC (dqdWr c) Func

-- FIXME: use show for the UID here? Perhaps need a different implVar function for UIDs
-- Changes a 'CodeVarChunk'\'s space from 'Vect' to 'Array'.
listToArray :: CodeVarChunk -> CodeVarChunk
listToArray c = newSpc (c ^. typ)
  where newSpc (Vect t) = CodeVC (CodeC (implVarAU (c +++ "_array")
          (c ^. term) (c ^. defn) (getA c)
          (Array t) (symbol c Implementation) (getUnit c)) Var) (c ^. obv)
        newSpc _ = c

-- FIXME: All of the below constructors should export some sort of 'CodeVar' chunk.

-- | Makes a variable that is implementation-only.
implVar :: UID -> NP -> String -> Space -> Symbol -> DefinedQuantityDict
implVar i ter desc sp sym = quantNoUnit' i ter (S desc) f sp
  where
    f :: Stage -> Symbol
    f Implementation = sym
    f Equational = Empty

-- | Similar to 'implVar', but takes in a 'Sentence' for the description rather than a 'String'.
implVar' :: UID -> NP -> Sentence -> Space -> Symbol -> DefinedQuantityDict
implVar' i ter desc sp sym = quantNoUnit' i ter desc f sp
  where
    f :: Stage -> Symbol
    f Implementation = sym
    f Equational = Empty

-- | Similar to 'implVarAU but takes a Sentence for the description rather than a String.
implVarAU :: UID -> NP -> Sentence -> Maybe String -> Space -> Symbol ->
  Maybe UnitDefn -> DefinedQuantityDict
implVarAU s np desc a t sym = quantAU s np desc a f t
  where f :: Stage -> Symbol
        f Implementation = sym
        f Equational = Empty
