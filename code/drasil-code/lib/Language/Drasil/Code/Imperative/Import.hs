{-# OPTIONS_GHC -Wno-redundant-constraints #-}
module Language.Drasil.Code.Imperative.Import (codeType, spaceCodeType,
  publicFunc, publicFuncProc, privateMethod, privateFuncProc, publicInOutFunc,
  publicInOutFuncProc, privateInOutMethod, privateInOutFuncProc, genConstructor,
  mkVar, mkVarProc, mkVal, mkValProc, convExpr, convExprProc, convStmt,
  convStmtProc, genModDef, genModDefProc, genModFuncs, genModFuncsProc,
  genModClasses, readData, readDataProc, renderC
) where

import Prelude hiding (sin, cos, tan, log, exp)
import Control.Lens ((^.))
import qualified Data.Map as Map (lookup)
import Control.Monad (liftM2,liftM3)
import Control.Monad.State (get, modify)
import Data.List ((\\), intersect)

import Drasil.Code.CodeVar (CodeIdea(codeName), CodeVarChunk, obv, quantvar,
  quantfunc, DefiningCodeExpr(..))
import qualified Drasil.Code.CodeExpr.Lang as S (CodeExpr(Set))
import Drasil.Code.CodeExpr.Lang (CodeExpr(..))
import Drasil.Database (UID, HasUID(..), IsChunk)
import Language.Drasil (HasSymbol, HasSpace(..),
  Space (Rational, Real), RealInterval(..), Constraint(..), Inclusive (..),
  sy, ($<), ($>), ($<=), ($>=), ($&&), in')
import Language.Drasil.Expr.Development (ArithBinOp(..), AssocArithOper(..),
  AssocBoolOper(..), AssocConcatOper(..), EqBinOp(..), LABinOp(..),
  OrdBinOp(..), UFunc(..), UFuncB(..), UFuncVV(..), UFuncVN(..), VVNBinOp(..),
  VVVBinOp(..), NVVBinOp(..), ESSBinOp(..), ESBBinOp(..))
import Language.Drasil.Code.Imperative.Comments (renderTermAndUnit)
import Language.Drasil.Code.Imperative.ConceptMatch (conceptToGOOL)
import Language.Drasil.Code.Imperative.GenerateGOOL (auxClass, fApp, fAppProc,
  ctorCall, genModuleWithImports, genModuleWithImportsProc, primaryClass)
import Language.Drasil.Code.Imperative.Helpers (convScope)
import Language.Drasil.Code.Imperative.Logging (logBody)
import Language.Drasil.Code.Imperative.DrasilState (GenState, DrasilState(..),
  ScopeType(..), genICName, lookupC, HasChoices(..))
import Language.Drasil.Chunk.Code (ccObjVar)
import Language.Drasil.Chunk.Parameter (ParameterChunk(..), PassBy(..), pcAuto)
import Language.Drasil.Code.CodeQuantityDicts (inFileName, inParams, consts)
import Language.Drasil.Choices (Comments(..), ConstantRepr(..),
  ConstantStructure(..), Structure(..), InternalConcept(..))
import Language.Drasil.CodeSpec (HasCodeSpec(..), HasAbstractICOProgram (..))
import Language.Drasil.Code.DataDesc (DataItem, LinePattern(Repeat, Straight),
  Data(Line, Lines, JunkData, Singleton), DataDesc, isLine, isLines, getInputs,
  getPatternInputs)
import Language.Drasil.Literal.Development
import Language.Drasil.Mod (Func(..), FuncData(..), FuncDef(..), FuncStmt(..),
  Mod(..), Name, Description, StateVariable(..), fstdecl)
import qualified Language.Drasil.Mod as M (Class(..))
import Drasil.Code.Printers.Plain (oneLineCodeSymbolDoc)

import Drasil.GOOL (Label, CSStateVar, NamedArgs, Initializers, OOProg, CS, FS,
  MS, VS, AttachmentSym(..), bodyStatements, BlockSym(..), TypeSym(..),
  OOTypeSym(..), VariableSym(..), VariableElim(..), VariableValue(..),
  ScopeSym(..), OOVariableSym(..), SelfSym(..), instanceVarSelf,
  VariableElim(..), ($->), ValueSym(..), Literal(..), VariableValue(..),
  NumericExpression(..), BooleanExpression(..), Comparison(..),
  ValueExpression(..), OOValueExpression(..), objMethodCallMixedArgs,
  Reference(..), Array(..), List(..), ListStatement(..), MultiStatement(..),
  ValueStatement(..), AssignStatement(..), DeclStatement(..), FileHandling(..),
  ReadFile(..), StringStatement(..), ControlStatement(..), ifNoElse,
  VisibilitySym(..), ParameterSym(..), MethodSym(..), OOMethodSym(..), pubDVar,
  privDVar, nonInitConstructor, convType, convTypeOO, VisibilityTag(..),
  CodeType(..), onStateValue, TypeElim, OODeclStatement, MathConstant, Argument,
  PrintFile, BodySym, InternalValueExp)
import qualified Drasil.GOOL as OO (CodeType(List, Array), Set(..), Literal)
import Drasil.GProc (ProcProg, NativeVector(..))
import Drasil.System (systemdb)

-- | Gets a chunk's 'CodeType', by checking which 'CodeType' the user has chosen to
-- match the chunk's 'Space' to.
codeType :: (HasSpace c) => c -> GenState CodeType
codeType c = spaceCodeType (c ^. typ)

-- | Gets the 'CodeType' for a 'Space', based on the user's choice.
spaceCodeType :: Space -> GenState CodeType
spaceCodeType s = do
  g <- get
  (g ^. spaceMatches) s

-- | If 'UID' for the variable is matched to a concept, call 'conceptToGOOL' to get
-- the GOOL code for the concept, and return.
-- If 'UID' is for a constant and user has chosen 'Inline', convert the constant's
-- defining 'Expr' to a value with 'convExpr'.
-- Otherwise, just a regular variable: construct it by calling the variable, then
-- call 'valueOf' to reference its value.
value
  ::
    ( ValueSym r val typ
    , Argument r val
    , OO.Literal r val typ
    , MathConstant r val
    , TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , VariableValue r var val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , SelfSym r var
    , InternalValueExp r var val typ
    , ValueExpression r var val binder typ
    , OOValueExpression r var val typ
    , List r val
    , Reference r val
    , OO.Set r val
    , TypeElim r typ
    , VariableElim r var typ
    )
  => UID -> Name -> VS (r typ) -> GenState (VS (r val))
value u s t = do
  g <- get
  let cs = g
      mm = cs ^. constMap
      constDef = do
        cd <- Map.lookup u mm
        maybeInline (g ^. conStruct) cd
      maybeInline Inline m = Just m
      maybeInline _ _ = Nothing
      cm = g ^. concMatches
      cdCncpt = Map.lookup u cm
  val <- maybe (valueOf <$> variable s t) (convExpr . (^. codeExpr)) constDef
  pure $ maybe val conceptToGOOL cdCncpt

-- | If variable is an input, construct it with 'var' and pass to inputVariable.
-- If variable is a constant and 'Var' constant representation is chosen,
-- construct it with 'var' and pass to 'constVariable'.
-- If variable is a constant and 'Const' constant representation is chosen,
-- construct it with 'classConst' and pass to 'constVariable'.
-- If variable is neither, just construct it with 'var' and return it.
variable
  ::
    ( TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , SelfSym r var
    , VariableElim r var typ
    , VariableValue r var val
    )
  => Name -> VS (r typ) -> GenState (VS (r var))
variable s t = do
  g <- get
  let cs = g
      defFunc Var = var
      defFunc Const = classConst
  if s `elem` fmap codeName (cs ^. inputs)
    then inputVariable (g ^. inStruct) Var (var s t)
    else if s `elem` fmap codeName (cs ^. constDefns)
      then constVariable (g ^. conStruct) (g ^. conRepr)
              ((defFunc $ g ^. conRepr) s t)
      else pure $ var s t

-- | If 'Unbundled' inputs, just return variable as-is.
-- If 'Bundled' inputs, access variable through object, where the object is self
-- if current module is InputParameters, 'inParams' otherwise.
-- Final case is for when 'constVariable' calls inputVariable, when user chooses
-- WithInputs for constant structure, inputs are 'Bundled', and constant
-- representation is 'Const'. Variable should be accessed through class, so
-- 'classVariable' is called.
inputVariable
  ::
    ( TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , SelfSym r var
    , VariableElim r var typ
    , VariableValue r var val
    )
  => Structure -> ConstantRepr -> VS (r var) -> GenState (VS (r var))
inputVariable Unbundled _ v = pure v
inputVariable Bundled Var v = do
  g <- get
  inClsName <- genICName InputParameters
  ip <- mkVar (quantvar inParams)
  pure $ if currentClass g == inClsName then instanceVarSelf v else valueOf ip $-> v
inputVariable Bundled Const v = do
  ip <- mkVar (quantvar inParams)
  classVariable ip v

-- | If 'Unbundled' constants, just return variable as-is.
-- If 'Bundled' constants and 'Var' constant representation, access variable
-- through 'consts' object.
-- If 'Bundled' constants and 'Const' constant representation, access variable
-- through class, so call 'classVariable'.
-- If constants stored 'WithInputs', call 'inputVariable'.
-- If constants are 'Inline'd, the generator should not be attempting to make a
-- variable for one of the constants.
constVariable
  ::
    ( TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , SelfSym r var
    , VariableElim r var typ
    , VariableValue r var val
    )
  => ConstantStructure -> ConstantRepr -> VS (r var) -> GenState (VS (r var))
constVariable (Store Unbundled) _ v = pure v
constVariable (Store Bundled) Var v = do
  cs <- mkVar (quantvar consts)
  pure $ valueOf cs $-> v
constVariable (Store Bundled) Const v = do
  cs <- mkVar (quantvar consts)
  classVariable cs v
constVariable WithInputs cr v = do
  g <- get
  inputVariable (g ^. inStruct) cr v
constVariable Inline _ _ = error $ "mkVar called on a constant, but user " <>
  "chose to Inline constants. Generator has a bug."

-- | For generating GOOL for a variable that is accessed through a class.
-- If the variable is not in the export map, then it is not a public class variable
-- and cannot be accessed, so throw an error.
-- If the variable is exported by the current module, use 'classVarAccess'.
-- If the variable is exported by a different module, use 'extClassVarAccess'.
classVariable
  :: (OOVariableSym r var val typ, VariableElim r var typ)
  => VS (r var) -> VS (r var) -> GenState (VS (r var))
classVariable c v = do
  g <- get
  let checkCurrent m = if currentModule g == m then classVarAccess else extClassVarAccess
  pure $ do
    v' <- v
    let nm = variableName v'
    maybe (error $ "Variable " <> nm <> " missing from export map")
      checkCurrent (Map.lookup nm (eMap g)) (onStateValue variableType c) v

-- | Generates a GOOL Value for a variable represented by a 'CodeVarChunk'.
mkVal
  ::
    ( ValueSym r val typ
    , Argument r val
    , OO.Literal r val typ
    , MathConstant r val
    , TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , VariableValue r var val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , SelfSym r var
    , InternalValueExp r var val typ
    , OOValueExpression r var val typ
    , List r val
    , Reference r val
    , OO.Set r val
    , TypeElim r typ
    , VariableElim r var typ
    )
  => CodeVarChunk -> GenState (VS (r val))
mkVal v = do
  t <- codeType v
  let toGOOLVal Nothing = value (v ^. uid) (codeName v) (convTypeOO t)
      toGOOLVal (Just o) = do
        ot <- codeType o
        pure $ valueOf $ instanceVarAccess (valueOf $ var (codeName o) (convTypeOO ot))
          (var (codeName v) (convTypeOO t))
  toGOOLVal (v ^. obv)

-- | Generates a GOOL Variable for a variable represented by a 'CodeVarChunk'.
mkVar
  ::
    ( TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , SelfSym r var
    , VariableElim r var typ
    , VariableValue r var val
    )
  => CodeVarChunk -> GenState (VS (r var))
mkVar v = do
  t <- codeType v
  let toGOOLVar Nothing = variable (codeName v) (convTypeOO t)
      toGOOLVar (Just o) = do
        ot <- codeType o
        pure $ instanceVarAccess (valueOf $ var (codeName o) (convTypeOO ot))
          (var (codeName v) (convTypeOO t))
  toGOOLVar (v ^. obv)

-- | Generates a GOOL Parameter for a parameter represented by a 'ParameterChunk'.
mkParam
  ::
    ( TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , VariableValue r var val
    , SelfSym r var
    , ParameterSym r param var
    , VariableElim r var typ
    )
  => ParameterChunk -> GenState (MS (r param))
mkParam p = do
  v <- mkVar (quantvar p)
  pure $ paramFunc (passBy p) v
  where paramFunc Ref = pointerParam
        paramFunc Val = param

-- | Generates a public function.
publicFunc
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Label
  -> VS (r typ)
  -> Description
  -> [ParameterChunk]
  -> Maybe Description
  -> [MS (r block)]
  -> GenState (MS (r mthd))
publicFunc n t desc ps r b = do
  modify (\st -> st {currentScope = Local})
  genMethod (function n public t) n desc ps r b

-- | Generates a public method.
publicMethod
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Label
  -> VS (r typ)
  -> Description
  -> [ParameterChunk]
  -> Maybe Description
  -> [MS (r block)]
  -> GenState (MS (r mthd))
publicMethod n t = do
  genMethod (method n public instanceLevel t) n

-- | Generates a private method.
privateMethod
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Label
  -> VS (r typ)
  -> Description
  -> [ParameterChunk]
  -> Maybe Description
  -> [MS (r block)]
  -> GenState (MS (r mthd))
privateMethod n t = do
  genMethod (method n private instanceLevel t) n

-- | Generates a public function, defined by its inputs and outputs.
publicInOutFunc
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Label
  -> Description
  -> [CodeVarChunk]
  -> [CodeVarChunk]
  -> [MS (r block)]
  -> GenState (MS (r mthd))
publicInOutFunc n = genInOutFunc (inOutFunc n public) (docInOutFunc n public) n

-- | Generates a private method, defined by its inputs and outputs.
privateInOutMethod
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Label
  -> Description
  -> [CodeVarChunk]
  -> [CodeVarChunk]
  -> [MS (r block)]
  -> GenState (MS (r mthd))
privateInOutMethod n = genInOutFunc (inOutMethod n private instanceLevel)
  (docInOutMethod n private instanceLevel) n

-- | Generates a constructor.
genConstructor
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Label
  -> Description
  -> [ParameterChunk]
  -> [MS (r block)]
  -> GenState (MS (r mthd))
genConstructor n desc p = do
  genMethod nonInitConstructor n desc p Nothing

-- | Generates a constructor that includes initialization of variables.
genInitConstructor
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Label
  -> Description
  -> [ParameterChunk]
  -> Initializers r var val
  -> [MS (r block)]
  -> GenState (MS (r mthd))
genInitConstructor n desc p is = genMethod (`constructor` is) n desc p
  Nothing

-- | Generates a function or method using the passed GOOL constructor. Other
-- parameters are the method's name, description, list of parameters,
-- description of what is returned (if applicable), and body.
genMethod
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => ([MS (r param)] -> MS (r bod) -> MS (r mthd))
  -> Label
  -> Description
  -> [ParameterChunk]
  -> Maybe Description
  -> [MS (r block)]
  -> GenState (MS (r mthd))
genMethod f n desc p r b = do
  g <- get
  vars <- mapM (mkVar . quantvar) p
  ps <- mapM mkParam p
  bod <- logBody n vars b
  let fn = f ps bod
  pComms <- mapM renderTermAndUnit p
  pure $ if CommentFunc `elem` g ^. commented
    then docFunc desc pComms r fn else fn

-- | Generates a function or method defined by its inputs and outputs.
-- Parameters are: the GOOL constructor to use, the equivalent GOOL constructor
-- for a documented function/method, the visibility, attachment, name, description,
-- list of inputs, list of outputs, and body.
genInOutFunc
  ::
    ( OO.Literal r val typ
    , TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , VariableValue r var val
    , SelfSym r var
    , ScopeSym r scope
    , MultiStatement r stmt
    , DeclStatement r bod stmt var scope val
    , FileHandling r stmt var val
    , PrintFile r stmt val
    , BlockSym r block stmt
    , BodySym r bod block
    , VariableElim r var typ
    )
  => ([VS (r var)] -> [VS (r var)] -> [VS (r var)] -> MS (r bod) -> MS (r mthd))
  -> (String -> [(String, VS (r var))] -> [(String, VS (r var))] -> [(String, VS (r var))] -> MS (r bod) -> MS (r mthd))
  -> Label
  -> Description
  -> [CodeVarChunk]
  -> [CodeVarChunk]
  -> [MS (r block)]
  -> GenState (MS (r mthd))
genInOutFunc f docf n desc ins' outs' b = do
  g <- get
  modify (\st -> st {currentScope = Local})
  let ins = ins' \\ outs'
      outs = outs' \\ ins'
      both = ins' `intersect` outs'
  inVs <- mapM mkVar ins
  outVs <- mapM mkVar outs
  bothVs <- mapM mkVar both
  bod <- logBody n (bothVs <> inVs) b
  pComms <- mapM renderTermAndUnit ins
  oComms <- mapM renderTermAndUnit outs
  bComms <- mapM renderTermAndUnit both
  pure $ if CommentFunc `elem` g ^. commented
    then docf desc (zip pComms inVs) (zip oComms outVs) (zip
    bComms bothVs) bod else f inVs outVs bothVs bod

-- | Converts an 'Expr' to a GOOL Value.
convExpr
  ::
    ( ValueSym r val typ
    , Argument r val
    , MathConstant r val
    , TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , VariableValue r var val
    , OO.Literal r val typ
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , SelfSym r var
    , InternalValueExp r var val typ
    , OOValueExpression r var val typ
    , List r val
    , Reference r val
    , OO.Set r val
    , TypeElim r typ
    , VariableElim r var typ
    )
  => CodeExpr -> GenState (VS (r val))
convExpr (Lit (Dbl d)) = do
  sm <- spaceCodeType Real
  let getLiteral Double = litDouble d
      getLiteral Float = litFloat (realToFrac d)
      getLiteral _ = error "convExpr: Real space matched to invalid CodeType; should be Double or Float"
  pure $ getLiteral sm
convExpr (Lit (ExactDbl d)) = convExpr $ Lit . Dbl $ fromInteger d
convExpr (Lit (Int i))      = pure $ litInt i
convExpr (Lit (Str s))      = pure $ litString s
convExpr (Lit (Perc a b)) = do
  sm <- spaceCodeType Rational
  let getLiteral Double = litDouble
      getLiteral Float = litFloat . realToFrac
      getLiteral _ = error "convExpr: Rational space matched to invalid CodeType; should be Double or Float"
  pure $ getLiteral sm (fromIntegral a / (10 ** fromIntegral b))
convExpr (AssocA Add l) = foldl1 (#+)  <$> mapM convExpr l
convExpr (AssocA Mul l) = foldl1 (#*)  <$> mapM convExpr l
convExpr (AssocB And l) = foldl1 (?&&) <$> mapM convExpr l
convExpr (AssocB Or l)  = foldl1 (?||) <$> mapM convExpr l
convExpr (AssocC SUnion l)  = foldl1 (#+) <$> mapM convExpr l
convExpr (C c)   = do
  g <- get
  let v = quantvar (lookupC g c)
  mkVal v
convExpr (FCall c x ns) = convCall c x ns fApp libFuncAppMixedArgs
convExpr (New c x ns) = convCall c x ns (\m _ -> ctorCall m)
  (\m _ -> libNewObjMixedArgs m)
convExpr (Message a m x ns) = do
  g <- get
  let objCd = quantvar (lookupC g a)
  o <- mkVal objCd
  convCall m x ns
    (\_ n t ps nas -> pure (objMethodCallMixedArgs t o n ps nas))
    (\_ n t -> objMethodCallMixedArgs t o n)
convExpr (Field o f) = do
  g <- get
  let ob  = quantvar (lookupC g o)
      fld = quantvar (lookupC g f)
  v <- mkVar (ccObjVar ob fld)
  pure $ valueOf v
convExpr (UnaryOp o u)    = unop o <$> convExpr u
convExpr (UnaryOpB o u)   = unopB o <$> convExpr u
convExpr (UnaryOpVV o u)  = unopVV o <$> convExpr u
convExpr (UnaryOpVN o u)  = unopVN o <$> convExpr u
convExpr (ArithBinaryOp Frac (Lit (Int a)) (Lit (Int b))) = do -- hack to deal with integer division
  sm <- spaceCodeType Rational
  let getLiteral Double = litDouble (fromIntegral a) #/ litDouble (fromIntegral b)
      getLiteral Float = litFloat (fromIntegral a) #/ litFloat (fromIntegral b)
      getLiteral _ = error "convExpr: Rational space matched to invalid CodeType; should be Double or Float"
  pure $ getLiteral sm
convExpr (ArithBinaryOp o a b) = liftM2 (arithBfunc o) (convExpr a) (convExpr b)
convExpr (LABinaryOp o a b)    = liftM2 (laBfunc o) (convExpr a) (convExpr b)
convExpr (EqBinaryOp o a b)    = liftM2 (eqBfunc o) (convExpr a) (convExpr b)
convExpr (OrdBinaryOp o a b)   = liftM2 (ordBfunc o) (convExpr a) (convExpr b)
convExpr (VVVBinaryOp o a b)   = liftM2 (vecVecVecBfunc o) (convExpr a) (convExpr b)
convExpr (VVNBinaryOp o a b)   = liftM2 (vecVecNumBfunc o) (convExpr a) (convExpr b)
convExpr (NVVBinaryOp o a b)   = liftM2 (numVecVecBfunc o) (convExpr a) (convExpr b)
convExpr (ESSBinaryOp o a b)   = liftM2 (elementSetSetBfunc o) (convExpr a) (convExpr b)
convExpr (ESBBinaryOp o a b)   = liftM2 (elementSetBoolBfunc o) (convExpr a) (convExpr b)
convExpr (Case c l)            = doit l -- FIXME this is sub-optimal
  where
    doit [] = error "should never happen" -- TODO: change error message?
    doit [(e,_)] = convExpr e -- should always be the else clause
    doit ((e,cond):xs) = liftM3 inlineIf (convExpr cond) (convExpr e)
      (convExpr (Case c xs))
convExpr (Matrix [l]) = do
  ar <- mapM convExpr l
                                    -- hd will never fail here
  pure $ litArray (valueType <$> head ar) ar
convExpr Matrix{} = error "convExpr: Matrix"
convExpr (S.Set s l) = do
  ar <- mapM convExpr l
  sm <- spaceCodeType s
  pure $ litSet (convTypeOO sm) ar
convExpr(Variable s (S.Set l _)) = do
  sm <- spaceCodeType l
  let varSet = var s (setType $ convTypeOO sm)
  pure $ valueOf varSet
convExpr(Variable _ _) = error "convExpr: Variable"
convExpr Operator{} = error "convExpr: Operator"
convExpr (RealI c ri)  = do
  g <- get
  convExpr $ renderRealInt (lookupC g c) ri

-- | Generates a function/method call, based on the 'UID' of the chunk representing
-- the function, the list of argument 'Expr's, the list of named argument 'Expr's,
-- the function call generator to use, and the library version of the function
-- call generator (used if the function is in the library export map).
convCall
  ::
    ( ValueSym r val typ
    , Argument r val
    , MathConstant r val
    , TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , VariableValue r var val
    , OO.Literal r val typ
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , SelfSym r var
    , InternalValueExp r var val typ
    , OOValueExpression r var val typ
    , List r val
    , Reference r val
    , OO.Set r val
    , TypeElim r typ
    , VariableElim r var typ
    )
  => UID
  -> [CodeExpr]
  -> [(UID, CodeExpr)]
  -> (Name -> Name -> VS (r typ) -> [VS (r val)] -> NamedArgs r var val -> GenState (VS (r val)))
  -> (Name -> Name -> VS (r typ) -> [VS (r val)] -> NamedArgs r var val -> VS (r val))
  -> GenState (VS (r val))
convCall c x ns f libf = do
  g <- get
  let mem = eMap g
      lem = libEMap g
      funcCd = quantfunc (lookupC g c)
      funcNm = codeName funcCd
  funcTp <- codeType funcCd
  args <- mapM convExpr x
  nms <- mapM (mkVar . quantvar . lookupC g . fst) ns
  nargs <- mapM (convExpr . snd) ns
  maybe (maybe (error $ "Call to non-existent function " <> funcNm)
      (\m -> pure $ libf m funcNm (convTypeOO funcTp) args (zip nms nargs))
      (Map.lookup funcNm lem))
    (\m -> f m funcNm (convTypeOO funcTp) args (zip nms nargs))
    (Map.lookup funcNm mem)

-- | Converts a 'Constraint' to a 'CodeExpr'.
renderC :: (IsChunk c, HasSymbol c) => c -> Constraint CodeExpr -> CodeExpr
renderC s (Range _ rr)         = renderRealInt s rr
renderC s (Elem _ rr)          = renderSet s rr
renderC _ (Eqn _ e)           = e

-- | Converts an interval ('RealInterval') to a 'CodeExpr'.
renderRealInt :: (IsChunk c, HasSymbol c) => c -> RealInterval CodeExpr CodeExpr -> CodeExpr
renderRealInt s (Bounded (Inc, a) (Inc, b)) = (a $<= sy s) $&& (sy s $<= b)
renderRealInt s (Bounded (Inc, a) (Exc, b)) = (a $<= sy s) $&& (sy s $<  b)
renderRealInt s (Bounded (Exc, a) (Inc, b)) = (a $<  sy s) $&& (sy s $<= b)
renderRealInt s (Bounded (Exc, a) (Exc, b)) = (a $<  sy s) $&& (sy s $<  b)
renderRealInt s (UpTo    (Inc, a))          = sy s $<= a
renderRealInt s (UpTo    (Exc, a))          = sy s $<  a
renderRealInt s (UpFrom  (Inc, a))          = sy s $>= a
renderRealInt s (UpFrom  (Exc, a))          = sy s $>  a

renderSet :: (IsChunk c, HasSymbol c) => c -> CodeExpr -> CodeExpr
renderSet e s = in' (Variable ("set_" <> oneLineCodeSymbolDoc e) s) (sy e)

-- | Maps a 'UFunc' to the corresponding GOOL unary function.
unop
  :: (NumericExpression r val, Reference r val)
  => UFunc -> (VS (r val) -> VS (r val))
unop Sqrt = (#/^)
unop Log  = log
unop Ln   = ln
unop Abs  = (#|)
unop Exp  = exp
unop Sin  = sin
unop Cos  = cos
unop Tan  = tan
unop Csc  = csc
unop Sec  = sec
unop Cot  = cot
unop Arcsin = arcsin
unop Arccos = arccos
unop Arctan = arctan
unop Neg  = (#~)
unop MakeRef = makeRef

-- | Similar to 'unop', but for the 'Not' constructor.
unopB :: (BooleanExpression r val) => UFuncB -> (VS (r val) -> VS (r val))
unopB Not = (?!)

-- | Similar to 'unop', but for vectors.
unopVN :: (List r val) => UFuncVN -> (VS (r val) -> VS (r val))
unopVN Dim = listSize
unopVN Norm = error "unop: Norm not implemented" -- TODO

-- | Similar to 'unop', but for vectors.
unopVV :: (ValueSym r val typ) => UFuncVV -> (VS (r val) -> VS (r val))
unopVV NegV = error "unop: Negation on Vectors not implemented" -- TODO

-- Maps an 'ArithBinOp' to it's corresponding GOOL binary function.
arithBfunc
  :: (NumericExpression r val)
  => ArithBinOp -> (VS (r val) -> VS (r val) -> VS (r val))
arithBfunc Pow  = (#^)
arithBfunc Subt = (#-)
arithBfunc Frac = (#/)

-- Maps an 'EqBinOp' to it's corresponding GOOL binary function.
eqBfunc
  :: (Comparison r val)
  => EqBinOp -> (VS (r val) -> VS (r val) -> VS (r val))
eqBfunc Eq  = (?==)
eqBfunc NEq = (?!=)

-- Maps an 'LABinOp' to it's corresponding GOOL binary function.
laBfunc
  :: (List r val)
  => LABinOp -> (VS (r val) -> VS (r val) -> VS (r val))
laBfunc Index = listAccess
laBfunc IndexOf = indexOf

-- Maps an 'OrdBinOp' to it's corresponding GOOL binary function.
ordBfunc
  :: (Comparison r val)
  => OrdBinOp -> (VS (r val) -> VS (r val) -> VS (r val))
ordBfunc Gt  = (?>)
ordBfunc Lt  = (?<)
ordBfunc LEq = (?<=)
ordBfunc GEq = (?>=)

-- Maps a 'VVVBinOp' to it's corresponding GOOL binary function.
vecVecVecBfunc :: VVVBinOp -> (VS (r val) -> VS (r val) -> VS (r val))
vecVecVecBfunc Cross = error "bfunc: Cross not implemented"
vecVecVecBfunc VAdd = error "bfunc: Vector addition not implemented"
vecVecVecBfunc VSub = error "bfunc: Vector subtraction not implemented"

-- Maps a 'VVNBinOp' to it's corresponding GOOL binary function.
vecVecNumBfunc :: VVNBinOp -> (VS (r val) -> VS (r val) -> VS (r val))
vecVecNumBfunc Dot = error "convExpr DotProduct"

-- Maps a 'NVVBinOp' to it's corresponding GOOL binary function.
numVecVecBfunc :: NVVBinOp -> (VS (r val) -> VS (r val) -> VS (r val))
numVecVecBfunc Scale = error "convExpr Scaling of Vectors"

-- Maps a 'ESSBinOp' to its corresponding GOOL binary function.
elementSetSetBfunc :: (OO.Set r val) => ESSBinOp -> (VS (r val) -> VS (r val) -> VS (r val))
elementSetSetBfunc SAdd = OO.setAdd
elementSetSetBfunc SRemove = OO.setRemove

-- Maps a 'ESSBinOp' to it's corresponding GOOL binary function.
elementSetBoolBfunc :: (OO.Set r val) => ESBBinOp -> (VS (r val) -> VS (r val) -> VS (r val))
elementSetBoolBfunc SContains = OO.contains

-- medium hacks --

-- | Converts a 'Mod' to GOOL.
genModDef
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Mod -> GenState (FS (r file))
genModDef (Mod n desc is cs fs) = genModuleWithImports n desc is (fmap
  Just . genFunc publicFunc [] <$> fs)
  (case cs of [] -> []
              (cl:cls) -> fmap Just (genClass primaryClass cl) :
                fmap (fmap Just . genClass auxClass) cls)

-- | Converts a 'Mod'\'s functions to GOOL.
genModFuncs
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Mod -> [GenState (MS (r mthd))]
genModFuncs (Mod _ _ _ _ fs) = genFunc publicFunc [] <$> fs

-- | Converts a 'Mod'\'s classes to GOOL.
genModClasses
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Mod -> [GenState (CS (r cls))]
genModClasses (Mod _ _ _ cs _) = genClass auxClass <$> cs

-- | Converts a Class (from the Mod AST) to GOOL.
-- The class generator to use is passed as a parameter.
genClass
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => (Name -> Maybe Name -> Description -> [CSStateVar r stvr] -> GenState [MS (r mthd)] -> GenState [MS (r mthd)] -> GenState (CS (r cls)))
  -> M.Class
  -> GenState (CS (r cls))
genClass f (M.ClassDef n i desc svs cs ms) = let svar Pub = pubDVar
                                                 svar Priv = privDVar
  in do
  modify (\st -> st {currentScope = Local})
  svrs <- mapM (\(SV s v) -> svar s . var (codeName v) .
                convTypeOO <$> codeType v) svs
  f n i desc svrs (mapM (genFunc publicMethod svs) cs)
                  (mapM (genFunc publicMethod svs) ms)

-- | Converts a 'Func' (from the Mod AST) to GOOL.
-- The function generator to use is passed as a parameter. Automatically adds
-- variable declaration statements for any undeclared variables. For methods,
-- the list of StateVariables is needed so they can be included in the list of
-- declared variables.
genFunc
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => (Name -> VS (r typ) -> Description -> [ParameterChunk] -> Maybe Description -> [MS (r block)] -> GenState (MS (r mthd)))
  -> [StateVariable]
  -> Func
  -> GenState (MS (r mthd))
genFunc f svs (FDef (FuncDef n desc parms o rd s)) = do
  g <- get
  modify (\st -> st {currentScope = Local})
  stmts <- mapM convStmt s
  vars <- mapM mkVar (fstdecl (g ^. systemdb) s
    \\ (fmap quantvar parms <> fmap stVar svs))
  t <- spaceCodeType o
  f n (convTypeOO t) desc parms rd [block $ (`varDec` local) <$> vars, block stmts]
genFunc _ svs (FDef (CtorDef n desc parms i s)) = do
  g <- get
  modify (\st -> st {currentScope = Local})
  inits <- mapM (convExpr . snd) i
  initvars <- mapM ((\iv -> var (codeName iv) . convTypeOO
    <$> codeType iv) . fst) i
  stmts <- mapM convStmt s
  vars <- mapM mkVar (fstdecl (g ^. systemdb) s
    \\ (fmap quantvar parms <> fmap stVar svs))
  genInitConstructor n desc parms (zip initvars inits)
    [block $ (`varDec` local) <$> vars, block stmts]
genFunc _ _ (FData (FuncData n desc ddef)) = do
  modify (\st -> st {currentScope = Local})
  genDataFunc n desc ddef

-- | Converts a 'FuncStmt' to a GOOL Statement.
convStmt
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , ValueSym r val typ
    , Argument r val
    , MathConstant r val
    , TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , VariableValue r var val
    , OO.Literal r val typ
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , SelfSym r var
    , InternalValueExp r var val typ
    , OOValueExpression r var val typ
    , Array r var val
    , List r val
    , ListStatement r stmt val
    , Reference r val
    , OO.Set r val
    , ScopeSym r scope
    , MultiStatement r stmt
    , ValueStatement r stmt val
    , AssignStatement r stmt var val
    , ControlStatement r bod stmt var val
    , DeclStatement r bod stmt var scope val
    , TypeElim r typ
    , VariableElim r var typ
    )
  => FuncStmt -> GenState (MS (r stmt))
convStmt (FAsg v (Matrix [es])) = do
  els <- mapM convExpr es
  v' <- mkVar v
  t <- codeType v
  let listFunc (OO.List _) = litList
      listFunc (OO.Array _) = litArray
      listFunc _ = error "Type mismatch between variable and value in assignment FuncStmt"
  pure $ assign v' (listFunc t (innerType $ variableType <$> v') els)
convStmt (FAsg v e) = do
  e' <- convExpr e
  v' <- mkVar v
  pure $ assign v' e'
convStmt (FAsgIndex v i e) = do
  e' <- convExpr e
  v' <- mkVar v
  t <- codeType v
  let asgFunc (OO.List _) = listSet (valueOf v') (litInt i) e'
      asgFunc (OO.Array _) = assign (arrayElem (valueOf v') (litInt i)) e'
      asgFunc _ = error "FAsgIndex used with non-indexed value"
  pure $ asgFunc t
convStmt (FFor v start end step st) = do
  stmts <- mapM convStmt st
  vari <- mkVar v
  start' <- convExpr start
  end' <- convExpr end
  step' <- convExpr step
  pure $ forRange vari start' end' step' (bodyStatements stmts)
convStmt (FForEach v e st) = do
  stmts <- mapM convStmt st
  vari <- mkVar v
  e' <- convExpr e
  pure $ forEach vari e' (bodyStatements stmts)
convStmt (FWhile e st) = do
  stmts <- mapM convStmt st
  e' <- convExpr e
  pure $ while e' (bodyStatements stmts)
convStmt (FCond e tSt []) = do
  stmts <- mapM convStmt tSt
  e' <- convExpr e
  pure $ ifNoElse [(e', bodyStatements stmts)]
convStmt (FCond e tSt eSt) = do
  stmt1 <- mapM convStmt tSt
  stmt2 <- mapM convStmt eSt
  e' <- convExpr e
  pure $ ifCond [(e', bodyStatements stmt1)] (bodyStatements stmt2)
convStmt (FRet e) = do
  e' <- convExpr e
  pure $ returnStmt e'
convStmt (FThrow s) = pure $ throw s
convStmt (FTry t c) = do
  stmt1 <- mapM convStmt t
  stmt2 <- mapM convStmt c
  pure $ tryCatch (bodyStatements stmt1) (bodyStatements stmt2)
convStmt FContinue = pure continue
convStmt (FDecDef v (Matrix [[]])) = do
  g <- get
  let scp = convScope $ currentScope g
  vari <- mkVar v
  let convDec (OO.List _) = listDec 0 vari
      convDec (OO.Array _) = arrayDec 0 undefined vari
      convDec _ = varDec vari
  (`convDec` scp) <$> codeType v
convStmt (FDecDef v e) = do
  g <- get
  let scp = convScope $ currentScope g
  v' <- mkVar v
  t <- codeType v
  let convDecDef (Matrix [lst]) = do
        let contDecDef (OO.List _) = listDecDef
            contDecDef (OO.Array _) = arrayDecDef
            contDecDef _ = error "Type mismatch between variable and value in declare-define FuncStmt"
        e' <- mapM convExpr lst
        pure $ contDecDef t v' scp e'
      convDecDef _ = do
        e' <- convExpr e
        pure $ varDecDef v' scp e'
  convDecDef e
convStmt (FFuncDef f ps sts) = do
  g <- get
  let scp = convScope $ currentScope g
  f' <- mkVar (quantvar f)
  pms <- mapM (mkVar . quantvar) ps
  b <- mapM convStmt sts
  pure $ funcDecDef f' scp pms (bodyStatements b)
convStmt (FVal e) = do
  e' <- convExpr e
  pure $ valStmt e'
convStmt (FMulti ss) = do
  stmts <- mapM convStmt ss
  pure $ multi stmts
convStmt (FAppend a b) = do
  a' <- convExpr a
  b' <- convExpr b
  pure $ listAppend a' b'

-- | Generates a function that reads a file whose format is based on the passed
-- 'DataDesc'.
genDataFunc
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Name -> Description -> DataDesc -> GenState (MS (r mthd))
genDataFunc nameTitle desc ddef = do
  let parms = getInputs ddef
  bod <- readData ddef
  publicFunc nameTitle void desc (pcAuto <$> quantvar inFileName : parms)
    Nothing bod

-- this is really ugly!!
-- | Read from a data description into an 'MS block' of 'MS Statement's.
readData
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , ValueSym r val typ
    , Argument r val
    , OO.Literal r val typ
    , MathConstant r val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , SelfSym r var
    , TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , VariableValue r var val
    , InternalValueExp r var val typ
    , ValueExpression r var val binder typ
    , OOValueExpression r var val typ
    , List r val
    , ListStatement r stmt val
    , Reference r val
    , OO.Set r val
    , ScopeSym r scope
    , DeclStatement r bod stmt var scope val
    , OODeclStatement r stmt var scope val
    , ControlStatement r bod stmt var val
    , StringStatement r stmt var val
    , FileHandling r stmt var val
    , ReadFile r stmt var val
    , TypeElim r typ
    , VariableElim r var typ
    )
  => DataDesc -> GenState [MS (r block)]
readData ddef = do
  g <- get
  let localScope = convScope $ currentScope g
  inD <- mapM (`inData` localScope) ddef
  v_filename <- mkVal (quantvar inFileName)
  pure [block $
    varDec var_infile localScope :
    (if any (\d -> isLine d || isLines d) ddef then [varDec var_line localScope,
    listDec 0 var_linetokens localScope ] else []) <>
    [listDec 0 var_lines localScope | any isLines ddef] <> (openFileR var_infile
    v_filename : concat inD <> [closeFile v_infile])]
  where inData
          ::
            ( BlockSym r block stmt
            , BodySym r bod block
            , OO.Literal r val typ
            , SelfSym r var
            , TypeSym r typ
            , OOTypeSym r typ
            , VariableSym r var typ
            , OOVariableSym r var val typ
            , VariableValue r var val
            , List r val
            , ListStatement r stmt val
            , ScopeSym r scope
            , DeclStatement r bod stmt var scope val
            , OODeclStatement r stmt var scope val
            , ControlStatement r bod stmt var val
            , StringStatement r stmt var val
            , ReadFile r stmt var val
            , VariableElim r var typ
            )
          => Data -> r scope -> GenState [MS (r stmt)]
        inData (Singleton v) _ = do
            vv <- mkVar v
            pure [getFileInput v_infile vv]
        inData JunkData _ = pure [discardFileLine v_infile]
        inData (Line lp d) scp = do
          lnI <- lineData Nothing lp scp
          pure $ [getFileInputLine v_infile var_line,
            stringSplit d var_linetokens v_line] <> lnI
        inData (Lines lp ls d) scp = do
          lnV <- lineData (Just "_temp") lp scp
          let readLines Nothing = [getFileInputAll v_infile var_lines,
                forRange var_i (litInt 0) (listSize v_lines) (litInt 1)
                  (bodyStatements $ stringSplit d var_linetokens (
                  listAccess v_lines v_i) : lnV)]
              readLines (Just numLines) = [forRange var_i (litInt 0)
                (litInt numLines) (litInt 1)
                (bodyStatements $
                  [getFileInputLine v_infile var_line,
                   stringSplit d var_linetokens v_line
                  ] <> lnV)]
          pure $ readLines ls
        ---------------
        lineData
          ::
            ( SelfSym r var
            , TypeSym r typ
            , OOTypeSym r typ
            , ScopeSym r scope
            , VariableSym r var typ
            , OOVariableSym r var val typ
            , VariableValue r var val
            , ListStatement r stmt val
            , DeclStatement r bod stmt var scope val
            , OODeclStatement r stmt var scope val
            , StringStatement r stmt var val
            , VariableElim r var typ
            )
          => Maybe String -> LinePattern -> r scope -> GenState [MS (r stmt)]
        lineData s p@(Straight _) _ = do
          vs <- getEntryVars s p
          pure [stringListVals vs v_linetokens]
        lineData s p@(Repeat ds) scp = do
          vs <- getEntryVars s p
          sequence $ clearTemps s ds scp <> (pure
            (stringListLists vs v_linetokens) : appendTemps s ds)
        ---------------
        clearTemps
          ::
            ( TypeSym r typ
            , OOTypeSym r typ
            , ScopeSym r scope
            , VariableSym r var typ
            , DeclStatement r bod stmt var scope val
            , OODeclStatement r stmt var scope val
            )
          => Maybe String -> [DataItem] -> r scope -> [GenState (MS (r stmt))]
        clearTemps Nothing    _  _   = []
        clearTemps (Just sfx) es scp = (\v -> clearTemp sfx v scp) <$> es
        ---------------
        clearTemp
          ::
            ( TypeSym r typ
            , OOTypeSym r typ
            , ScopeSym r scope
            , VariableSym r var typ
            , DeclStatement r bod stmt var scope val
            , OODeclStatement r stmt var scope val
            )
          => String -> DataItem -> r scope -> GenState (MS (r stmt))
        clearTemp sfx v scp = (\t -> listDecDef (var (codeName v <> sfx)
          (innerType $ convTypeOO t)) scp []) <$> codeType v
        ---------------
        appendTemps
          ::
            ( ListStatement r stmt val
            , VariableSym r var typ
            , VariableValue r var val
            , TypeSym r typ
            , OOTypeSym r typ
            )
          => Maybe String -> [DataItem] -> [GenState (MS (r stmt))]
        appendTemps Nothing _ = []
        appendTemps (Just sfx) es = appendTemp sfx <$> es
        ---------------
        appendTemp
          ::
            ( ListStatement r stmt val
            , VariableSym r var typ
            , VariableValue r var val
            , TypeSym r typ
            , OOTypeSym r typ
            )
          => String -> DataItem -> GenState (MS (r stmt))
        appendTemp sfx v = (\t -> listAppend
          (valueOf $ var (codeName v) (convTypeOO t))
          (valueOf $ var (codeName v <> sfx) (convTypeOO t))) <$> codeType v

-- | Get entry variables.
getEntryVars
  ::
    ( TypeSym r typ
    , OOTypeSym r typ
    , VariableSym r var typ
    , OOVariableSym r var val typ
    , SelfSym r var
    , VariableElim r var typ
    , VariableValue r var val
    )
  => Maybe String -> LinePattern -> GenState [VS (r var)]
getEntryVars s lp = mapM (maybe mkVar (\st v -> codeType v >>=
  (variable (codeName v <> st) . innerType . convTypeOO))
    s) (getPatternInputs lp)

-- Procedural Versions --

-- | If 'UID' for the variable is matched to a concept, call 'conceptToGOOL' to get
-- the GOOL code for the concept, and return.
-- If 'UID' is for a constant and user has chosen 'Inline', convert the constant's
-- defining 'Expr' to a value with 'convExpr'.
-- Otherwise, just a regular variable: construct it by calling the variable, then
-- call 'valueOf' to reference its value.
valueProc
  ::
    ( TypeSym r typ
    , ValueSym r val typ
    , OO.Literal r val typ
    , NativeVector r val typ
    , MathConstant r val
    , VariableSym r var typ
    , VariableValue r var val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , Argument r val
    , List r val
    , Reference r val
    , OO.Set r val
    , TypeElim r typ
    )
  => UID -> Name -> VS (r typ) -> GenState (VS (r val))
valueProc u s t = do
  g <- get
  let cs = g
      mm = cs ^. constMap
      constDef = do
        cd <- Map.lookup u mm
        maybeInline (g ^. conStruct) cd
      maybeInline Inline m = Just m
      maybeInline _ _ = Nothing
      cm = g ^. concMatches
      cdCncpt = Map.lookup u cm
  val <- maybe (valueOf <$> variableProc s t)
                (convExprProc . (^. codeExpr)) constDef
  pure $ maybe val conceptToGOOL cdCncpt

-- | If variable is an input, construct it with 'var' and pass to inputVariable.
-- If variable is a constant and 'Var' constant representation is chosen,
-- construct it with 'var' and pass to 'constVariable'.
-- If variable is a constant and 'Const' constant representation is chosen,
-- construct it with 'constant' and pass to 'constVariable'.
-- If variable is neither, just construct it with 'var' and return it.
variableProc
  :: (VariableSym r var typ)
  => Name -> VS (r typ) -> GenState (VS (r var))
variableProc s t = do
  g <- get
  let cs = g
      defFunc Var = var
      defFunc Const = constant -- This might be wrong
  if s `elem` fmap codeName (cs ^. inputs)
    then inputVariableProc (g ^. inStruct) Var (var s t)
    else if s `elem` fmap codeName (cs ^. constDefns)
      then constVariableProc (g ^. conStruct) (g ^. conRepr)
              ((defFunc $ g ^. conRepr) s t)
      else pure $ var s t

-- | If 'Unbundled' inputs, just return variable as-is.
-- If 'Bundled' inputs, throw an error, since procedural renderers
-- don't support 'Bundled' inputs yet.
inputVariableProc
  :: (VariableSym r var typ)
  => Structure -> ConstantRepr -> VS (r var) -> GenState (VS (r var))
inputVariableProc Unbundled _ v = pure v
inputVariableProc Bundled _ _ = error "inputVariableProc: Procedural renderers do not support bundled inputs"

-- | If 'Unbundled' constants, just return variable as-is.
-- If 'Bundled' constants, throw an error, since procedural renderers
-- don't support 'Bundled' constants yet.
-- If constants stored 'WithInputs', call 'inputVariable'.
-- If constants are 'Inline'd, the generator should not be attempting to make a
-- variable for one of the constants.
constVariableProc
  :: (VariableSym r var typ)
  => ConstantStructure
  -> ConstantRepr
  -> VS (r var)
  -> GenState (VS (r var))
constVariableProc (Store Unbundled) _ v = pure v
constVariableProc (Store Bundled) _ _ = error "constVariableProc: Procedural renderers do not support bundled constants"
constVariableProc WithInputs cr v = do
  g <- get
  inputVariableProc (g ^. inStruct) cr v
constVariableProc Inline _ _ = error $ "mkVar called on a constant, but user " <>
  "chose to Inline constants. Generator has a bug."

-- | Generates a GOOL Value for a variable represented by a 'CodeVarChunk'.
mkValProc
  ::
    ( NativeVector r val typ
    , TypeSym r typ
    , ValueSym r val typ
    , OO.Literal r val typ
    , MathConstant r val
    , VariableSym r var typ
    , VariableValue r var val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , Argument r val
    , List r val
    , Reference r val
    , OO.Set r val
    , TypeElim r typ
    )
  => CodeVarChunk -> GenState (VS (r val))
mkValProc v = do
  t <- codeType v
  let toGOOLVal Nothing = valueProc (v ^. uid) (codeName v) (convType t)
      toGOOLVal (Just _) = error "mkValProc: Procedural renderers do not support objects"
  toGOOLVal (v ^. obv)

-- | Generates a GOOL Variable for a variable represented by a 'CodeVarChunk'.
mkVarProc
  :: (TypeSym r typ, VariableSym r var typ)
  => CodeVarChunk -> GenState (VS (r var))
mkVarProc v = do
  t <- codeType v
  let toGOOLVar Nothing = variableProc (codeName v) (convType t)
      toGOOLVar (Just _) = error "mkVarProc: Procedural renderers do not support objects"
  toGOOLVar (v ^. obv)

-- | Converts a 'Mod' to GOOL.
genModDefProc
  ::
    ( NativeVector r val typ
    , MathConstant r val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , VariableValue r var val
    , DeclStatement r bod stmt var scope val
    , AssignStatement r stmt var val
    , ControlStatement r bod stmt var val
    , StringStatement r stmt var val
    , FileHandling r stmt var val
    , ReadFile r stmt var val
    , PrintFile r stmt val
    , Argument r val
    , Array r var val
    , List r val
    , Reference r val
    , OO.Set r val
    , ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ
    , TypeElim r typ
    )
  => Mod -> GenState (FS (r file))
genModDefProc (Mod n desc is cs fs) = case cs of
  [] -> genModuleWithImportsProc n desc is
          (fmap Just . genFuncProc publicFuncProc [] <$> fs)
  _  -> error "genModDefProc: Procedural renderers do not support classes"

-- | Generates a GOOL Parameter for a parameter represented by a 'ParameterChunk'.
mkParamProc
  :: (TypeSym r typ, VariableSym r var typ, ParameterSym r param var)
  => ParameterChunk -> GenState (MS (r param))
mkParamProc p = do
  v <- mkVarProc (quantvar p)
  pure $ paramFunc (passBy p) v
  where paramFunc Ref = pointerParam
        paramFunc Val = param

-- | Generates a public function.
publicFuncProc
  ::
    ( TypeSym r typ
    , OO.Literal r val typ
    , VariableSym r var typ
    , VariableValue r var val
    , ParameterSym r param var
    , VisibilitySym r vis
    , ScopeSym r scope
    , MultiStatement r stmt
    , DeclStatement r bod stmt var scope val
    , FileHandling r stmt var val
    , PrintFile r stmt val
    , BlockSym r block stmt
    , BodySym r bod block
    , MethodSym r mthd vis param bod var typ
    , VariableElim r var typ
    )
  => Label
  -> VS (r typ)
  -> Description
  -> [ParameterChunk]
  -> Maybe Description
  -> [MS (r block)]
  -> GenState (MS (r mthd))
publicFuncProc n t desc ps r b = do
  modify (\st -> st {currentScope = Local})
  genMethodProc (function n public t) n desc ps r b

-- | Generates a private function.
privateFuncProc
  ::
    ( TypeSym r typ
    , OO.Literal r val typ
    , VariableSym r var typ
    , VariableValue r var val
    , ParameterSym r param var
    , VisibilitySym r vis
    , ScopeSym r scope
    , MultiStatement r stmt
    , DeclStatement r bod stmt var scope val
    , FileHandling r stmt var val
    , PrintFile r stmt val
    , BlockSym r block stmt
    , BodySym r bod block
    , MethodSym r mthd vis param bod var typ
    , VariableElim r var typ
    )
  => Label
  -> VS (r typ)
  -> Description
  -> [ParameterChunk]
  -> Maybe Description
  -> [MS (r block)]
  -> GenState (MS (r mthd))
privateFuncProc n t desc ps r b = do
  modify (\st -> st {currentScope = Local})
  genMethodProc (function n private t) n desc ps r b

-- | Generates a function or method using the passed GOOL constructor. Other
-- parameters are the method's name, description, list of parameters,
-- description of what is returned (if applicable), and body.
genMethodProc
  ::
    ( TypeSym r typ
    , OO.Literal r val typ
    , VariableSym r var typ
    , VariableValue r var val
    , ParameterSym r param var
    , ScopeSym r scope
    , MultiStatement r stmt
    , DeclStatement r bod stmt var scope val
    , FileHandling r stmt var val
    , PrintFile r stmt val
    , BlockSym r block stmt
    , BodySym r bod block
    , MethodSym r mthd vis param bod var typ
    , VariableElim r var typ
    )
  => ([MS (r param)] -> MS (r bod) -> MS (r mthd))
  -> Label
  -> Description
  -> [ParameterChunk]
  -> Maybe Description
  -> [MS (r block)]
  -> GenState (MS (r mthd))
genMethodProc f n desc p r b = do
  g <- get
  vars <- mapM (mkVarProc . quantvar) p
  ps <- mapM mkParamProc p
  bod <- logBody n vars b
  let fn = f ps bod
  pComms <- mapM renderTermAndUnit p
  pure $ if CommentFunc `elem` (g ^. commented)
    then docFunc desc pComms r fn else fn

-- | Converts a 'Func' (from the Mod AST) to GOOL.
-- The function generator to use is passed as a parameter. Automatically adds
-- variable declaration statements for any undeclared variables. For methods,
-- the list of StateVariables is needed so they can be included in the list of
-- declared variables.
genFuncProc
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , ValueSym r val typ
    , NativeVector r val typ
    , OO.Literal r val typ
    , MathConstant r val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , VariableSym r var typ
    , VariableValue r var val
    , ParameterSym r param var
    , VisibilitySym r vis
    , ScopeSym r scope
    , MultiStatement r stmt
    , ValueStatement r stmt val
    , DeclStatement r bod stmt var scope val
    , AssignStatement r stmt var val
    , ControlStatement r bod stmt var val
    , StringStatement r stmt var val
    , FileHandling r stmt var val
    , ReadFile r stmt var val
    , PrintFile r stmt val
    , Argument r val
    , Array r var val
    , List r val
    , ListStatement r stmt val
    , Reference r val
    , MethodSym r mthd vis param bod var typ
    , OO.Set r val
    , TypeElim r typ
    , VariableElim r var typ
    )
  => (Name -> VS (r typ) -> Description -> [ParameterChunk] -> Maybe Description -> [MS (r block)] -> GenState (MS (r mthd)))
  -> [StateVariable]
  -> Func
  -> GenState (MS (r mthd))
genFuncProc f svs (FDef (FuncDef n desc parms o rd s)) = do
  g <- get
  modify (\st -> st {currentScope = Local})
  stmts <- mapM convStmtProc s
  vars <- mapM mkVarProc (fstdecl (g ^. systemdb) s
    \\ (fmap quantvar parms <> fmap stVar svs))
  t <- spaceCodeType o
  f n (convType t) desc parms rd [block $ (`varDec` local) <$> vars, block stmts]
genFuncProc _ _ (FDef (CtorDef {})) = error "genFuncProc: Procedural renderers do not support constructors"
genFuncProc _ _ (FData (FuncData n desc ddef)) = genDataFuncProc n desc ddef

-- | Converts a 'Mod'\'s functions to GOOL.
genModFuncsProc
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , ValueSym r val typ
    , OO.Literal r val typ
    , NativeVector r val typ
    , MathConstant r val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , VariableSym r var typ
    , VariableValue r var val
    , ParameterSym r param var
    , VisibilitySym r vis
    , ScopeSym r scope
    , MultiStatement r stmt
    , ValueStatement r stmt val
    , DeclStatement r bod stmt var scope val
    , AssignStatement r stmt var val
    , ControlStatement r bod stmt var val
    , StringStatement r stmt var val
    , FileHandling r stmt var val
    , ReadFile r stmt var val
    , PrintFile r stmt val
    , Argument r val
    , Array r var val
    , List r val
    , ListStatement r stmt val
    , Reference r val
    , MethodSym r mthd vis param bod var typ
    , OO.Set r val
    , TypeElim r typ
    , VariableElim r var typ
    )
  => Mod -> [GenState (MS (r mthd))]
genModFuncsProc (Mod _ _ _ _ fs) = genFuncProc publicFuncProc [] <$> fs

-- this is really ugly!!
-- | Read from a data description into an 'MS block' of 'MS Statement's.
readDataProc
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , ValueSym r val typ
    , OO.Literal r val typ
    , NativeVector r val typ
    , MathConstant r val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , VariableSym r var typ
    , VariableValue r var val
    , ScopeSym r scope
    , DeclStatement r bod stmt var scope val
    , ControlStatement r bod stmt var val
    , StringStatement r stmt var val
    , FileHandling r stmt var val
    , ReadFile r stmt var val
    , Argument r val
    , List r val
    , ListStatement r stmt val
    , Reference r val
    , OO.Set r val
    , TypeElim r typ
    )
  => DataDesc -> GenState [MS (r block)]
readDataProc ddef = do
  g <- get
  let localScope = convScope $ currentScope g
  inD <- mapM (`inData` localScope) ddef
  v_filename <- mkValProc (quantvar inFileName)
  pure [block $
    varDec var_infile localScope :
    (if any (\d -> isLine d || isLines d) ddef then [varDec var_line localScope,
    listDec 0 var_linetokens localScope] else []) <>
    [listDec 0 var_lines localScope | any isLines ddef] <> (openFileR var_infile
    v_filename : concat inD <> [closeFile v_infile])]
  where inData
          ::
            ( BlockSym r block stmt
            , BodySym r bod block
            , TypeSym r typ
            , OO.Literal r val typ
            , VariableSym r var typ
            , VariableValue r var val
            , ScopeSym r scope
            , NativeVector r val typ
            , List r val
            , ListStatement r stmt val
            , DeclStatement r bod stmt var scope val
            , ControlStatement r bod stmt var val
            , StringStatement r stmt var val
            , ReadFile r stmt var val
            )
          => Data -> r scope -> GenState [MS (r stmt)]
        inData (Singleton v) _ = do
            vv <- mkVarProc v
            pure [getFileInput v_infile vv]
        inData JunkData _ = pure [discardFileLine v_infile]
        inData (Line lp d) scp = do
          lnI <- lineData Nothing lp scp
          pure $ [getFileInputLine v_infile var_line,
            stringSplit d var_linetokens v_line] <> lnI
        inData (Lines lp ls d) scp = do
          lnV <- lineData (Just "_temp") lp scp
          let readLines Nothing = [getFileInputAll v_infile var_lines,
                forRange var_i (litInt 0) (listSize v_lines) (litInt 1)
                  (bodyStatements $ stringSplit d var_linetokens (
                  listAccess v_lines v_i) : lnV)]
              readLines (Just numLines) = [forRange var_i (litInt 0)
                (litInt numLines) (litInt 1)
                (bodyStatements $
                  [getFileInputLine v_infile var_line,
                   stringSplit d var_linetokens v_line
                  ] <> lnV)]
          pure $ readLines ls
        ---------------
        lineData
          ::
            ( TypeSym r typ
            , VariableSym r var typ
            , VariableValue r var val
            , NativeVector r val typ
            , ScopeSym r scope
            , ListStatement r stmt val
            , DeclStatement r bod stmt var scope val
            , StringStatement r stmt var val
            )
          => Maybe String -> LinePattern -> r scope -> GenState [MS (r stmt)]
        lineData s p@(Straight _) _ = do
          vs <- getEntryVarsProc s p
          pure [stringListVals vs v_linetokens]
        lineData s p@(Repeat ds) scp = do
          vs <- getEntryVarsProc s p
          sequence $ clearTemps s ds scp <> (pure
            (stringListLists vs v_linetokens) : appendTemps s ds)
        ---------------
        clearTemps
          ::
            ( TypeSym r typ
            , VariableSym r var typ
            , ScopeSym r scope
            , DeclStatement r bod stmt var scope val
            )
          => Maybe String -> [DataItem] -> r scope -> [GenState (MS (r stmt))]
        clearTemps Nothing    _  _   = []
        clearTemps (Just sfx) es scp = (\v -> clearTemp sfx v scp) <$> es
        ---------------
        clearTemp
          ::
            ( TypeSym r typ
            , VariableSym r var typ
            , ScopeSym r scope
            , DeclStatement r bod stmt var scope val
            )
          => String -> DataItem -> r scope -> GenState (MS (r stmt))
        clearTemp sfx v scp = (\t -> listDecDef (var (codeName v <> sfx)
          (innerType $ convType t)) scp []) <$> codeType v
        ---------------
        appendTemps
          ::
            ( TypeSym r typ
            , ListStatement r stmt val
            , VariableSym r var typ
            , VariableValue r var val
            )
          => Maybe String -> [DataItem] -> [GenState (MS (r stmt))]
        appendTemps Nothing _ = []
        appendTemps (Just sfx) es = appendTemp sfx <$> es
        ---------------
        appendTemp
          ::
            ( TypeSym r typ
            , ListStatement r stmt val
            , VariableSym r var typ
            , VariableValue r var val
            )
          => String -> DataItem -> GenState (MS (r stmt))
        appendTemp sfx v = (\t -> listAppend
          (valueOf $ var (codeName v) (convType t))
          (valueOf $ var (codeName v <> sfx) (convType t))) <$> codeType v

-- | Get entry variables.
getEntryVarsProc
  :: (TypeSym r typ, VariableSym r var typ)
  => Maybe String -> LinePattern -> GenState [VS (r var)]
getEntryVarsProc s lp = mapM (maybe mkVarProc (\st v -> codeType v >>=
  (variableProc (codeName v <> st) . innerType . convType))
    s) (getPatternInputs lp)

-- | Converts an 'Expr' to a GOOL Value.
convExprProc
  ::
    ( TypeSym r typ
    , ValueSym r val typ
    , OO.Literal r val typ
    , MathConstant r val
    , VariableSym r var typ
    , VariableValue r var val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , Argument r val
    , NativeVector r val typ
    , Reference r val
    , OO.Set r val
    , List r val
    , TypeElim r typ
    )
  => CodeExpr -> GenState (VS (r val))
convExprProc (Lit (Dbl d)) = do
  sm <- spaceCodeType Real
  let getLiteral Double = litDouble d
      getLiteral Float = litFloat (realToFrac d)
      getLiteral _ = error "convExprProc: Real space matched to invalid CodeType; should be Double or Float"
  pure $ getLiteral sm
convExprProc (Lit (ExactDbl d)) = convExprProc $ Lit . Dbl $ fromInteger d
convExprProc (Lit (Int i))      = pure $ litInt i
convExprProc (Lit (Str s))      = pure $ litString s
convExprProc (Lit (Perc a b)) = do
  sm <- spaceCodeType Rational
  let getLiteral Double = litDouble
      getLiteral Float = litFloat . realToFrac
      getLiteral _ = error "convExprProc: Rational space matched to invalid CodeType; should be Double or Float"
  pure $ getLiteral sm (fromIntegral a / (10 ** fromIntegral b))
convExprProc (AssocA Add l) = foldl1 (#+)  <$> mapM convExprProc l
convExprProc (AssocA Mul l) = foldl1 (#*)  <$> mapM convExprProc l
convExprProc (AssocB And l) = foldl1 (?&&) <$> mapM convExprProc l
convExprProc (AssocB Or l)  = foldl1 (?||) <$> mapM convExprProc l
convExprProc (AssocC SUnion l)  = foldl1 (#+) <$> mapM convExprProc l
convExprProc (C c) = do
  g <- get
  let v = quantvar (lookupC g c)
  mkValProc v
convExprProc (FCall c x ns) = convCallProc c x ns fAppProc libFuncAppMixedArgs
convExprProc (New {}) = error "convExprProc: Procedural renderers do not support object creation"
convExprProc (Message {}) = error "convExprProc: Procedural renderers do not support methods"
convExprProc (Field _ _) = error "convExprProc: Procedural renderers do not support object field access"
convExprProc (UnaryOp o u)    = unop o <$> convExprProc u
convExprProc (UnaryOpB o u)   = unopB o <$> convExprProc u
convExprProc (UnaryOpVV NegV u) = vecScale (litDouble (-1)) <$> convExprProc u
convExprProc (UnaryOpVN Dim u)  = listSize <$> convExprProc u
convExprProc (UnaryOpVN Norm u) = vecMag <$> convExprProc u
convExprProc (ArithBinaryOp Frac (Lit (Int a)) (Lit (Int b))) = do -- hack to deal with integer division
  sm <- spaceCodeType Rational
  let getLiteral Double = litDouble (fromIntegral a) #/ litDouble (fromIntegral b)
      getLiteral Float = litFloat (fromIntegral a) #/ litFloat (fromIntegral b)
      getLiteral _ = error "convExprProc: Rational space matched to invalid CodeType; should be Double or Float"
  pure $ getLiteral sm
convExprProc (ArithBinaryOp o a b) = liftM2 (arithBfunc o) (convExprProc a) (convExprProc b)
convExprProc (LABinaryOp o a b)    = liftM2 (laBfunc o) (convExprProc a) (convExprProc b)
convExprProc (EqBinaryOp o a b)    = liftM2 (eqBfunc o) (convExprProc a) (convExprProc b)
convExprProc (OrdBinaryOp o a b)   = liftM2 (ordBfunc o) (convExprProc a) (convExprProc b)
convExprProc (VVVBinaryOp VAdd a b)  = liftM2 vecAdd (convExprProc a) (convExprProc b)
convExprProc (VVVBinaryOp VSub a b) = liftM2 (\x y -> vecAdd x (vecScale (litDouble (-1)) y)) (convExprProc a) (convExprProc b)
convExprProc (VVVBinaryOp Cross _ _) = error "convExprProc: Cross product not implemented"
convExprProc (VVNBinaryOp Dot a b)   = liftM2 vecDot (convExprProc a) (convExprProc b)
convExprProc (NVVBinaryOp Scale a b) = liftM2 vecScale (convExprProc a) (convExprProc b)
convExprProc (ESSBinaryOp o a b)   = liftM2 (elementSetSetBfunc o) (convExprProc a) (convExprProc b)
convExprProc (ESBBinaryOp o a b)   = liftM2 (elementSetBoolBfunc o) (convExprProc a) (convExprProc b)
convExprProc (Case c l)            = doit l -- FIXME this is sub-optimal
  where
    doit [] = error "should never happen" -- TODO: change error message?
    doit [(e,_)] = convExprProc e -- should always be the else clause
    doit ((e,cond):xs) = liftM3 inlineIf (convExprProc cond) (convExprProc e)
      (convExprProc (Case c xs))
convExprProc (Matrix [l]) = do
  ar <- mapM convExprProc l
                                    -- hd will never fail here
  pure $ litArray (valueType <$> head ar) ar
convExprProc Matrix{} = error "convExprProc: Matrix"
convExprProc (S.Set s l) = do
  ar <- mapM convExprProc l
  sm <- spaceCodeType s
  pure $ litSet (convType sm) ar
convExprProc (Variable s (S.Set l _)) = do
  sm <- spaceCodeType l
  let varSet = var s (setType $ convType sm)
  pure $ valueOf varSet
convExprProc (Variable _ _) = error "convExpr: Variable"
convExprProc Operator{} = error "convExprProc: Operator"
convExprProc (RealI c ri)  = do
  g <- get
  convExprProc $ renderRealInt (lookupC g c) ri

-- | Generates a function call, based on the 'UID' of the chunk representing
-- the function, the list of argument 'Expr's, the list of named argument 'Expr's,
-- the function call generator to use, and the library version of the function
-- call generator (used if the function is in the library export map).
convCallProc
  ::
    ( TypeSym r typ
    , ValueSym r val typ
    , OO.Literal r val typ
    , MathConstant r val
    , VariableSym r var typ
    , VariableValue r var val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , Argument r val
    , List r val
    , NativeVector r val typ
    , Reference r val
    , OO.Set r val
    , TypeElim r typ
    )
  => UID
  -> [CodeExpr]
  -> [(UID, CodeExpr)]
  -> (Name -> Name -> VS (r typ) -> [VS (r val)] -> NamedArgs r var val -> GenState (VS (r val)))
  -> (Name -> Name -> VS (r typ) -> [VS (r val)] -> NamedArgs r var val -> VS (r val))
  -> GenState (VS (r val))
convCallProc c x ns f libf = do
  g <- get
  let mem = eMap g
      lem = libEMap g
      funcCd = quantfunc (lookupC g c)
      funcNm = codeName funcCd
  funcTp <- codeType funcCd
  args <- mapM convExprProc x
  nms <- mapM (mkVarProc . quantvar . lookupC g . fst) ns
  nargs <- mapM (convExprProc . snd) ns
  maybe (maybe (error $ "Call to non-existent function " <> funcNm)
      (\m -> pure $ libf m funcNm (convType funcTp) args (zip nms nargs))
      (Map.lookup funcNm lem))
    (\m -> f m funcNm (convType funcTp) args (zip nms nargs))
    (Map.lookup funcNm mem)

-- | Converts a 'FuncStmt' to a GOOL Statement.
convStmtProc
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , ValueSym r val typ
    , OO.Literal r val typ
    , MathConstant r val
    , ScopeSym r scope
    , VariableSym r var typ
    , VariableValue r var val
    , BooleanExpression r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , Comparison r val
    , Argument r val
    , Array r var val
    , List r val
    , ListStatement r stmt val
    , NativeVector r val typ
    , Reference r val
    , OO.Set r val
    , MultiStatement r stmt
    , ValueStatement r stmt val
    , DeclStatement r bod stmt var scope val
    , AssignStatement r stmt var val
    , ControlStatement r bod stmt var val
    , TypeElim r typ
    , VariableElim r var typ
    )
  => FuncStmt -> GenState (MS (r stmt))
convStmtProc (FAsg v (Matrix [es])) = do
  els <- mapM convExprProc es
  v' <- mkVarProc v
  t <- codeType v
  let listFunc (OO.List _) = litList
      listFunc (OO.Array _) = litArray
      listFunc _ = error "Type mismatch between variable and value in assignment FuncStmt"
  pure $ assign v' (listFunc t (innerType $ variableType <$> v')
    els)
convStmtProc (FAsg v e) = do
  e' <- convExprProc e
  v' <- mkVarProc v
  pure $ assign v' e'
convStmtProc (FAsgIndex v i e) = do
  e' <- convExprProc e
  v' <- mkVarProc v
  t <- codeType v
  let asgFunc (OO.List _) = listSet (valueOf v') (litInt i) e'
      asgFunc (OO.Array _) = assign (arrayElem (valueOf v') (litInt i)) e'
      asgFunc _ = error "FAsgIndex used with non-indexed value"
  pure $ asgFunc t
convStmtProc (FFor v start end step st) = do
  stmts <- mapM convStmtProc st
  vari <- mkVarProc v
  start' <- convExprProc start
  end' <- convExprProc end
  step' <- convExprProc step
  pure $ forRange vari start' end' step' (bodyStatements stmts)
convStmtProc (FForEach v e st) = do
  stmts <- mapM convStmtProc st
  vari <- mkVarProc v
  e' <- convExprProc e
  pure $ forEach vari e' (bodyStatements stmts)
convStmtProc (FWhile e st) = do
  stmts <- mapM convStmtProc st
  e' <- convExprProc e
  pure $ while e' (bodyStatements stmts)
convStmtProc (FCond e tSt []) = do
  stmts <- mapM convStmtProc tSt
  e' <- convExprProc e
  pure $ ifNoElse [(e', bodyStatements stmts)]
convStmtProc (FCond e tSt eSt) = do
  stmt1 <- mapM convStmtProc tSt
  stmt2 <- mapM convStmtProc eSt
  e' <- convExprProc e
  pure $ ifCond [(e', bodyStatements stmt1)] (bodyStatements stmt2)
convStmtProc (FRet e) = do
  e' <- convExprProc e
  pure $ returnStmt e'
convStmtProc (FThrow s) = pure $ throw s
convStmtProc (FTry t c) = do
  stmt1 <- mapM convStmtProc t
  stmt2 <- mapM convStmtProc c
  pure $ tryCatch (bodyStatements stmt1) (bodyStatements stmt2)
convStmtProc FContinue = pure continue
convStmtProc (FDecDef v (Matrix [[]])) = do
  g <- get
  let scp = convScope $ currentScope g
  vari <- mkVarProc v
  let convDec (OO.List _) = listDec 0 vari
      convDec (OO.Array _) = arrayDec 0 undefined vari
      convDec _ = varDec vari
  (`convDec` scp) <$> codeType v
convStmtProc (FDecDef v e) = do
  g <- get
  let scp = convScope $ currentScope g
  v' <- mkVarProc v
  t <- codeType v
  let convDecDef (Matrix [lst]) = do
        let contDecDef (OO.List _) = listDecDef
            contDecDef (OO.Array _) = arrayDecDef
            contDecDef _ = error "Type mismatch between variable and value in declare-define FuncStmt"
        e' <- mapM convExprProc lst
        pure $ contDecDef t v' scp e'
      convDecDef _ = do
        e' <- convExprProc e
        pure $ varDecDef v' scp e'
  convDecDef e
convStmtProc (FFuncDef f ps sts) = do
  g <- get
  let scp = convScope $ currentScope g
  f' <- mkVarProc (quantvar f)
  pms <- mapM (mkVarProc . quantvar) ps
  b <- mapM convStmtProc sts
  pure $ funcDecDef f' scp pms (bodyStatements b)
convStmtProc (FVal e) = do
  e' <- convExprProc e
  pure $ valStmt e'
convStmtProc (FMulti ss) = do
  stmts <- mapM convStmtProc ss
  pure $ multi stmts
convStmtProc (FAppend a b) = do
  a' <- convExprProc a
  b' <- convExprProc b
  pure $ listAppend a' b'

-- | Generates a function that reads a file whose format is based on the passed
-- 'DataDesc'.
genDataFuncProc
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , ValueSym r val typ
    , NativeVector r val typ
    , OO.Literal r val typ
    , MathConstant r val
    , BooleanExpression r val
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , ScopeSym r scope
    , VariableSym r var typ
    , VariableValue r var val
    , ParameterSym r param var
    , VisibilitySym r vis
    , DeclStatement r bod stmt var scope val
    , ControlStatement r bod stmt var val
    , StringStatement r stmt var val
    , FileHandling r stmt var val
    , ReadFile r stmt var val
    , PrintFile r stmt val
    , Argument r val
    , List r val
    , ListStatement r stmt val
    , Reference r val
    , OO.Set r val
    , MultiStatement r stmt
    , MethodSym r mthd vis param bod var typ
    , TypeElim r typ
    , VariableElim r var typ
    )
  => Name -> Description -> DataDesc -> GenState (MS (r mthd))
genDataFuncProc nameTitle desc ddef = do
  let parms = getInputs ddef
  bod <- readDataProc ddef
  publicFuncProc nameTitle void desc (pcAuto <$> quantvar inFileName : parms)
    Nothing bod

-- | Generates a public function, defined by its inputs and outputs.
publicInOutFuncProc
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , OO.Literal r val typ
    , VariableSym r var typ
    , VariableValue r var val
    , VisibilitySym r vis
    , ScopeSym r scope
    , MultiStatement r stmt
    , DeclStatement r bod stmt var scope val
    , FileHandling r stmt var val
    , PrintFile r stmt val
    , MethodSym r mthd vis param bod var typ
    , VariableElim r var typ
    )
  => Label
  -> Description
  -> [CodeVarChunk]
  -> [CodeVarChunk]
  -> [MS (r block)]
  -> GenState (MS (r mthd))
publicInOutFuncProc n = genInOutFuncProc (inOutFunc n public) (docInOutFunc n public) n

-- | Generates a private function, defined by its inputs and outputs.
privateInOutFuncProc
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , OO.Literal r val typ
    , VariableSym r var typ
    , VariableValue r var val
    , VisibilitySym r vis
    , ScopeSym r scope
    , MultiStatement r stmt
    , DeclStatement r bod stmt var scope val
    , FileHandling r stmt var val
    , PrintFile r stmt val
    , MethodSym r mthd vis param bod var typ
    , VariableElim r var typ
    )
  => Label
  -> Description
  -> [CodeVarChunk]
  -> [CodeVarChunk]
  -> [MS (r block)]
  -> GenState (MS (r mthd))
privateInOutFuncProc n = genInOutFuncProc (inOutFunc n private) (docInOutFunc n private) n

-- | Generates a function or method defined by its inputs and outputs.
-- Parameters are: the GOOL constructor to use, the equivalent GOOL constructor
-- for a documented function/method, the visibility, attachment, name, description,
-- list of inputs, list of outputs, and body.
genInOutFuncProc
  ::
    ( TypeSym r typ
    , OO.Literal r val typ
    , VariableSym r var typ
    , VariableValue r var val
    , ScopeSym r scope
    , MultiStatement r stmt
    , DeclStatement r bod stmt var scope val
    , FileHandling r stmt var val
    , PrintFile r stmt val
    , BlockSym r block stmt
    , BodySym r bod block
    , VariableElim r var typ
    )
  => ([VS (r var)] -> [VS (r var)] -> [VS (r var)] -> MS (r bod) -> MS (r mthd))
  -> (String -> [(String, VS (r var))] -> [(String, VS (r var))] -> [(String, VS (r var))] -> MS (r bod) -> MS (r mthd))
  -> Label
  -> Description
  -> [CodeVarChunk]
  -> [CodeVarChunk]
  -> [MS (r block)]
  -> GenState (MS (r mthd))
genInOutFuncProc f docf n desc ins' outs' b = do
  g <- get
  modify (\st -> st {currentScope = Local})
  let ins = ins' \\ outs'
      outs = outs' \\ ins'
      both = ins' `intersect` outs'
  inVs <- mapM mkVarProc ins
  outVs <- mapM mkVarProc outs
  bothVs <- mapM mkVarProc both
  bod <- logBody n (bothVs <> inVs) b
  pComms <- mapM renderTermAndUnit ins
  oComms <- mapM renderTermAndUnit outs
  bComms <- mapM renderTermAndUnit both
  pure $ if CommentFunc `elem` g ^. commented
    then docf desc (zip pComms inVs) (zip oComms outVs) (zip
    bComms bothVs) bod else f inVs outVs bothVs bod

-- Used for readData and readDataProc
l_line, l_lines, l_linetokens, l_infile, l_i :: Label
var_line, var_lines, var_linetokens, var_infile, var_i ::
  (TypeSym r typ, VariableSym r var typ) => VS (r var)
v_line, v_lines, v_linetokens, v_infile, v_i ::
  (TypeSym r typ, VariableSym r var typ, VariableValue r var val) => VS (r val)
l_line = "line"
var_line = var l_line string
v_line = valueOf var_line
l_lines = "lines"
var_lines = var l_lines (listType string)
v_lines = valueOf var_lines
l_linetokens = "linetokens"
var_linetokens = var l_linetokens (listType string)
v_linetokens = valueOf var_linetokens
l_infile = "infile"
var_infile = var l_infile infile
v_infile = valueOf var_infile
l_i = "i"
var_i = var l_i int
v_i = valueOf var_i
