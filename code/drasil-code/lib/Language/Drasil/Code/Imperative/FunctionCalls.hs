module Language.Drasil.Code.Imperative.FunctionCalls (
  genAllInputCalls, genAllInputCallsProc, genInputCall, genInputCallProc,
  genDerivedCall, genDerivedCallProc, genConstraintCall, genConstraintCallProc,
  genCalcCall, genCalcCallProc, genOutputCall, genOutputCallProc
) where

import Data.List ((\\), intersect)
import qualified Data.Map as Map (lookup)
import Data.Maybe (catMaybes)
import Control.Applicative ((<|>))
import Control.Monad.State (get)

import Drasil.Code.CodeVar (CodeIdea(codeName), CodeVarChunk, quantvar)
import Language.Drasil.Code.Imperative.GenerateGOOL (fApp, fAppProc, fAppInOut,
  fAppInOutProc)
import Language.Drasil.Code.Imperative.Helpers (convScope)
import Language.Drasil.Code.Imperative.Import (codeType, mkVal, mkValProc,
  mkVar, mkVarProc)
import Language.Drasil.Code.Imperative.Parameters (getCalcParams,
  getConstraintParams, getDerivedIns, getDerivedOuts, getInputFormatIns,
  getInputFormatOuts, getOutputParams)
import Language.Drasil.Code.Imperative.DrasilState (GenState, DrasilState(..),
  genICName)
import Language.Drasil.Chunk.CodeDefinition (CodeDefinition)
import Language.Drasil.Mod (Name)
import Language.Drasil.Choices (InternalConcept(..))

import Drasil.GOOL (MS, VS, TypeSym(..), OOTypeSym, ScopeSym, ValueSym,
  OOVariableSym, VariableValue(..), ValueStatement(valStmt), DeclStatement(..),
  convType, convTypeOO, FuncAppStatement, TypeElim, VariableSym,
  VariableElim, Argument, Set, ValueExpression, Comparison, BooleanExpression,
  MathConstant, List, SelfSym, OOFuncAppStatement, InternalValueExp, Literal,
  OOValueExpression)
import Drasil.GProc (NativeVector, Reference, NumericExpression)

-- | Generates calls to all of the input-related functions. First is the call to
-- the function for reading inputs, then the function for calculating derived
-- inputs, then the function for checking input constraints.
genAllInputCalls
  ::
    ( ValueSym val typ
    , Argument val
    , Literal val typ
    , MathConstant val
    , TypeSym typ
    , OOTypeSym typ
    , VariableSym var typ
    , OOVariableSym var val typ
    , VariableValue var val
    , BooleanExpression val
    , Comparison val
    , NumericExpression val
    , ValueExpression var val binder typ
    , SelfSym var
    , InternalValueExp var val typ
    , OOValueExpression var val typ
    , List val
    , Reference val
    , Set val
    , ValueStatement stmt val
    , FuncAppStatement stmt var val
    , OOFuncAppStatement stmt var val
    , TypeElim typ
    , VariableElim var typ
    )
  => GenState [MS stmt]
genAllInputCalls = do
  gi <- genInputCall
  dv <- genDerivedCall
  ic <- genConstraintCall
  pure $ catMaybes [gi, dv, ic]

-- | Generates a call to the function for reading inputs from a file.
genInputCall
  ::
    ( TypeSym typ
    , OOTypeSym typ
    , VariableSym var typ
    , OOVariableSym var val typ
    , VariableValue var val
    , SelfSym var
    , FuncAppStatement stmt var val
    , OOFuncAppStatement stmt var val
    , VariableElim var typ
    )
  => GenState (Maybe (MS stmt))
genInputCall = do
  giName <- genICName GetInput
  genInOutCall giName getInputFormatIns getInputFormatOuts

-- | Generates a call to the function for calculating derived inputs.
genDerivedCall
  ::
    ( TypeSym typ
    , OOTypeSym typ
    , VariableSym var typ
    , OOVariableSym var val typ
    , VariableValue var val
    , SelfSym var
    , FuncAppStatement stmt var val
    , OOFuncAppStatement stmt var val
    , VariableElim var typ
    )
  => GenState (Maybe (MS stmt))
genDerivedCall = do
  dvName <- genICName DerivedValuesFn
  genInOutCall dvName getDerivedIns getDerivedOuts

-- | Generates a call to the function for checking constraints on the input.
genConstraintCall
  ::
    ( ValueSym val typ
    , Argument val
    , Literal val typ
    , MathConstant val
    , TypeSym typ
    , OOTypeSym typ
    , VariableSym var typ
    , OOVariableSym var val typ
    , VariableValue var val
    , BooleanExpression val
    , Comparison val
    , NumericExpression val
    , ValueExpression var val binder typ
    , SelfSym var
    , InternalValueExp var val typ
    , OOValueExpression var val typ
    , List val
    , Reference val
    , Set val
    , ValueStatement stmt val
    , TypeElim typ
    , VariableElim var typ
    )
  => GenState (Maybe (MS stmt))
genConstraintCall = do
  icName <- genICName InputConstraintsFn
  val <- genFuncCall icName void getConstraintParams
  pure $ valStmt <$> val

-- | Generates a call to a calculation function, given the 'CodeDefinition' for the
-- value being calculated.
genCalcCall
  ::
    ( ValueSym val typ
    , Argument val
    , Literal val typ
    , MathConstant val
    , TypeSym typ
    , OOTypeSym typ
    , VariableSym var typ
    , OOVariableSym var val typ
    , ScopeSym scope
    , VariableValue var val
    , BooleanExpression val
    , Comparison val
    , NumericExpression val
    , ValueExpression var val binder typ
    , SelfSym var
    , InternalValueExp var val typ
    , OOValueExpression var val typ
    , List val
    , Reference val
    , Set val
    , DeclStatement bod stmt var scope val
    , TypeElim typ
    , VariableElim var typ
    )
  => CodeDefinition -> GenState (Maybe (MS stmt))
genCalcCall c = do
  g <- get
  let scp = convScope $ currentScope g
  t <- codeType c
  val <- genFuncCall (codeName c) (convTypeOO t) (getCalcParams c)
  v <- mkVar (quantvar c)
  pure $ varDecDef v scp <$> val

-- | Generates a call to the function for printing outputs.
genOutputCall
  ::
    ( ValueSym val typ
    , Argument val
    , Literal val typ
    , MathConstant val
    , TypeSym typ
    , OOTypeSym typ
    , VariableSym var typ
    , OOVariableSym var val typ
    , VariableValue var val
    , BooleanExpression val
    , Comparison val
    , NumericExpression val
    , ValueExpression var val binder typ
    , SelfSym var
    , InternalValueExp var val typ
    , OOValueExpression var val typ
    , List val
    , Reference val
    , Set val
    , ValueStatement stmt val
    , TypeElim typ
    , VariableElim var typ
    )
  => GenState (Maybe (MS stmt))
genOutputCall = do
  woName <- genICName WriteOutput
  val <- genFuncCall woName void getOutputParams
  pure $ valStmt <$> val

-- | Generates a function call given the name, return type, and arguments to
-- the function.
genFuncCall
  ::
    ( ValueSym val typ
    , Argument val
    , Literal val typ
    , MathConstant val
    , TypeSym typ
    , OOTypeSym typ
    , VariableSym var typ
    , OOVariableSym var val typ
    , VariableValue var val
    , BooleanExpression val
    , Comparison val
    , NumericExpression val
    , ValueExpression var val binder typ
    , SelfSym var
    , InternalValueExp var val typ
    , OOValueExpression var val typ
    , List val
    , Reference val
    , Set val
    , TypeElim typ
    , VariableElim var typ
    )
  => Name
  -> VS typ
  -> GenState [CodeVarChunk]
  -> GenState (Maybe (VS val))
genFuncCall n t funcPs = do
  mm <- genCall n
  let genFuncCall' Nothing = pure Nothing
      genFuncCall' (Just m) = do
        cs <- funcPs
        pvals <- mapM mkVal cs
        val <- fApp m n t pvals []
        pure $ Just val
  genFuncCall' mm

-- | Generates a function call given the name, inputs, and outputs for the
-- function.
genInOutCall
  ::
    ( TypeSym typ
    , OOTypeSym typ
    , VariableSym var typ
    , OOVariableSym var val typ
    , VariableValue var val
    , SelfSym var
    , FuncAppStatement stmt var val
    , OOFuncAppStatement stmt var val
    , VariableElim var typ
    )
  => Name
  -> GenState [CodeVarChunk]
  -> GenState [CodeVarChunk]
  -> GenState (Maybe (MS stmt))
genInOutCall n inFunc outFunc = do
  mm <- genCall n
  let genInOutCall' Nothing = pure Nothing
      genInOutCall' (Just m) = do
        ins' <- inFunc
        outs' <- outFunc
        ins <- mapM mkVar (ins' \\ outs')
        outs <- mapM mkVar (outs' \\ ins')
        both <- mapM mkVar (ins' `intersect` outs')
        stmt <- fAppInOut m n (valueOf <$> ins) outs both
        pure $ Just stmt
  genInOutCall' mm

-- | Gets the name of the module containing the function being called.
-- If the function is not in either the module export map or class definition map,
--   return 'Nothing'.
-- If the function is not in module export map but is in the class definition map,
-- that means it is a private function, so return 'Nothing' unless it is in the
-- current class.
genCall :: Name -> GenState (Maybe Name)
genCall n = do
  g <- get
  let currc = currentClass g
      genCallExported Nothing = genCallInClass (Map.lookup n $ clsMap g)
      genCallExported m = pure m
      genCallInClass Nothing = pure Nothing
      genCallInClass (Just c) = if c == currc then pure $ Map.lookup c (eMap
        g) <|> error (c <> " class missing from export map")
        else pure Nothing
  genCallExported $ Map.lookup n (eMap g)

-- Procedural Versions --

-- | Generates calls to all of the input-related functions. First is the call to
-- the function for reading inputs, then the function for calculating derived
-- inputs, then the function for checking input constraints.
genAllInputCallsProc
  ::
    ( TypeSym typ
    , ValueSym val typ
    , Literal val typ
    , MathConstant val
    , VariableSym var typ
    , VariableValue var val
    , BooleanExpression val
    , Comparison val
    , NumericExpression val
    , ValueExpression var val binder typ
    , NativeVector val typ
    , FuncAppStatement stmt var val
    , Argument val
    , List val
    , Reference val
    , Set val
    , ValueStatement stmt val
    , TypeElim typ
    )
  => GenState [MS stmt]
genAllInputCallsProc = do
  gi <- genInputCallProc
  dv <- genDerivedCallProc
  ic <- genConstraintCallProc
  pure $ catMaybes [gi, dv, ic]

-- | Generates a call to the function for reading inputs from a file.
genInputCallProc
  ::
    ( FuncAppStatement stmt var val
    , TypeSym typ
    , VariableSym var typ
    , VariableValue var val
    )
  => GenState (Maybe (MS stmt))
genInputCallProc = do
  giName <- genICName GetInput
  genInOutCallProc giName getInputFormatIns getInputFormatOuts

-- | Generates a call to the function for calculating derived inputs.
genDerivedCallProc
  ::
    ( FuncAppStatement stmt var val
    , TypeSym typ
    , VariableSym var typ
    , VariableValue var val
    )
  => GenState (Maybe (MS stmt))
genDerivedCallProc = do
  dvName <- genICName DerivedValuesFn
  genInOutCallProc dvName getDerivedIns getDerivedOuts

-- | Generates a call to the function for checking constraints on the input.
genConstraintCallProc
  ::
    ( TypeSym typ
    , ValueSym val typ
    , Literal val typ
    , MathConstant val
    , VariableSym var typ
    , VariableValue var val
    , BooleanExpression val
    , Comparison val
    , NumericExpression val
    , ValueExpression var val binder typ
    , NativeVector val typ
    , Argument val
    , List val
    , Reference val
    , Set val
    , ValueStatement stmt val
    , TypeElim typ
    )
  => GenState (Maybe (MS stmt))
genConstraintCallProc = do
  icName <- genICName InputConstraintsFn
  val <- genFuncCallProc icName void getConstraintParams
  pure $ valStmt <$> val

-- | Generates a call to a calculation function, given the 'CodeDefinition' for the
-- value being calculated.
genCalcCallProc
  ::
    ( TypeSym typ
    , ValueSym val typ
    , Literal val typ
    , MathConstant val
    , VariableValue var val
    , BooleanExpression val
    , Comparison val
    , NumericExpression val
    , VariableSym var typ
    , ScopeSym scope
    , ValueExpression var val binder typ
    , DeclStatement bod stmt var scope val
    , Argument val
    , List val
    , NativeVector val typ
    , Reference val
    , Set val
    , TypeElim typ
    )
  => CodeDefinition -> GenState (Maybe (MS stmt))
genCalcCallProc c = do
  g <- get
  let scp = convScope $ currentScope g
  t <- codeType c
  val <- genFuncCallProc (codeName c) (convType t) (getCalcParams c)
  v <- mkVarProc (quantvar c)
  pure $ (`varDecDef` scp) v <$> val

-- | Generates a call to the function for printing outputs.
genOutputCallProc
  ::
    ( TypeSym typ
    , ValueSym val typ
    , Literal val typ
    , MathConstant val
    , VariableSym var typ
    , VariableValue var val
    , BooleanExpression val
    , Comparison val
    , NumericExpression val
    , ValueExpression var val binder typ
    , Argument val
    , List val
    , NativeVector val typ
    , Reference val
    , Set val
    , ValueStatement stmt val
    , TypeElim typ
    )
  => GenState (Maybe (MS stmt))
genOutputCallProc = do
  woName <- genICName WriteOutput
  val <- genFuncCallProc woName void getOutputParams
  pure $ valStmt <$> val

-- | Generates a function call given the name, return type, and arguments to
-- the function.
genFuncCallProc
  ::
    ( TypeSym typ
    , ValueSym val typ
    , Literal val typ
    , MathConstant val
    , VariableSym var typ
    , VariableValue var val
    , BooleanExpression val
    , Comparison val
    , NumericExpression val
    , ValueExpression var val binder typ
    , Argument val
    , List val
    , NativeVector val typ
    , Reference val
    , Set val
    , TypeElim typ
    )
  => Name
  -> VS typ
  -> GenState [CodeVarChunk]
  -> GenState (Maybe (VS val))
genFuncCallProc n t funcPs = do
  mm <- genCall n
  let genFuncCall' Nothing = pure Nothing
      genFuncCall' (Just m) = do
        cs <- funcPs
        pvals <- mapM mkValProc cs
        val <- fAppProc m n t pvals []
        pure $ Just val
  genFuncCall' mm

-- | Generates a function call given the name, inputs, and outputs for the
-- function.
genInOutCallProc
  ::
    ( FuncAppStatement stmt var val
    , TypeSym typ
    , VariableSym var typ
    , VariableValue var val
    )
  => Name
  -> GenState [CodeVarChunk]
  -> GenState [CodeVarChunk]
  -> GenState (Maybe (MS stmt))
genInOutCallProc n inFunc outFunc = do
  mm <- genCall n
  let genInOutCall' Nothing = pure Nothing
      genInOutCall' (Just m) = do
        ins' <- inFunc
        outs' <- outFunc
        ins <- mapM mkVarProc (ins' \\ outs')
        outs <- mapM mkVarProc (outs' \\ ins')
        both <- mapM mkVarProc (ins' `intersect` outs')
        stmt <- fAppInOutProc m n (valueOf <$> ins) outs both
        pure $ Just stmt
  genInOutCall' mm
