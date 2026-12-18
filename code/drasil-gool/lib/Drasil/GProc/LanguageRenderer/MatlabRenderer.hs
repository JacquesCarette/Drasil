-- | The logic to render MATLAB code is contained in this module.
module Drasil.GProc.LanguageRenderer.MatlabRenderer (
  -- * MATLAB Code Configuration -- defines syntax of all MATLAB code
  mlProg, mlName, mlVersion
) where

import Drasil.Shared.InterfaceCommon (Label, BodySym(..), BlockSym(..),
  TypeSym(..), TypeString(..), TypeElim(..), VariableSym(..), VariableElim(..),
  ValueSym(..), Argument(..), Literal(..), MathConstant(..), VariableValue(..),
  CommandLineArgs(..), NumericExpression(..), BooleanExpression(..),
  Comparison(..), ValueExpression(..), extFuncApp, IndexTranslator(..),
  Reference(..), Array(..), List(..), ListStatement(..), Set(..),
  NativeVectorType(..), NativeVector(..), InternalList(..), EmptyStatement(..),
  MultiStatement(..), ValueStatement(..), AssignStatement(..), DeclStatement(..),
  PrintConsole(..), ReadConsole(..), FileHandling(..), PrintFile(..),
  ReadFile(..), StringStatement(..), FuncAppStatement(..), CommentStatement(..),
  ControlStatement(..), switchAsIf, VisibilitySym(..), ScopeSym(..),
  ParameterSym(..), BinderSym(..), BinderElim(..), MethodSym(..), funcApp, (&=),
  bodyStatements)
import Drasil.GProc.InterfaceProc (ProcProg, ProgramSym(..),
  FileSym(..), ModuleSym(..))

import Drasil.Shared.RendererClassesCommon (CommonRenderSym, ImportSym(..),
  RenderBody(..), BodyElim, RenderBlock(..), BlockElim, RenderType(..),
  InternalTypeElim(..), RenderVariable(..), InternalVarElim(variableBind),
  RenderValue(..), ValueElim(..), InternalListFunc(..), RenderFunction(..),
  FunctionElim(functionType), InternalAssignStmt(..), InternalIOStmt(..),
  InternalControlStmt(..), RenderStatement(..), StatementElim(..),
  StatementTerm(..), RenderVisibility(..), VisibilityElim, MethodTypeSym(..),
  RenderParam(..), ParamElim(parameterName, parameterType), RenderMethod(..),
  MethodElim, BlockCommentSym(..), ScopeElim(..), InternalBinderElim(..))
import qualified Drasil.Shared.RendererClassesCommon as RC (body, block,
  variable, value, valueInt, visibility, parameter, method)
import Drasil.GProc.RendererClassesProc (ProcRenderSym, RenderFile(..),
  RenderMod(..), ModuleElim, ProcRenderMethod(..))
import qualified Drasil.GProc.LanguageRenderer.AbstractProc as A (fileDoc,
  docMod, fileFromData, modFromData, function, innerType)
import qualified Drasil.Shared.LanguageRenderer as R (commentedMod,
  commentedItem, parameterList, body, addComments, multiStmt, sqrt, abs, log10,
  log, exp, sin, cos, tan, asin, acos, atan, floor, ceil, break, continue,
  assign, comment)
import qualified Drasil.GProc.RendererClassesProc as RC (module')
import qualified Drasil.Shared.LanguageRenderer.LanguagePolymorphic as G (
  param, docFunc, var, multiBody, block, multiBlock, negateOp, plusOp, minusOp,
  multOp, divideOp, equalOp, greaterOp, greaterEqualOp, lessOp, lessEqualOp, csc,
  sec, cot, valueOf, litChar, litDouble, litInt, litString, funcAppMixedArgs,
  call, print, ifCond, listAccess, smartAdd, local, lambda, varDecInit)
import qualified Drasil.Shared.LanguageRenderer.CommonPseudoOO as CP (mainBody,
  functionDoc, docInOutFunc', inOutCall, multiAssign, intToIndex', indexToInt',
  listDecDef, argExists, multiReturn, litSet)
import qualified Drasil.Shared.LanguageRenderer.CLike as C (andOp, orOp, litTrue,
  litFalse, while, statement)
import qualified Drasil.Shared.LanguageRenderer.Common as CS (varDecDef,
  extVar, funcType, listSize)
import qualified Drasil.Shared.LanguageRenderer.Macros as M (ifExists,
  increment1, decrement1, listSlice, stringListVals, stringListLists)
import Drasil.Shared.AST (Terminator(..), FileType(Combined), fileD, md,
  updateMod, MethodData, mthd, mthdName, updateMthd, ParamData, paramVar,
  paramDoc, pd, ProgData, TypeData(..), td, cType, vd, val, valPrec, valInt,
  valType, varName, varType, varBind, varDoc, vard, progD, mthdDoc, modDoc,
  FuncData(fType), fd, ScopeData, sd, ScopeTag(..), BinderD(..), bindFormD,
  FileData, ModData, VarData, ValData)
import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.LanguageRenderer.Constructors (unOpPrec,
  powerPrec, multPrec, unExpr, unExpr', binExpr, binExpr', mkStateVal, mkVal,
  mkStateVar, compEqualPrec, typeUnExpr, typeBinExpr)
import Drasil.Shared.LanguageRenderer (listSep', valueList, intValue, binderList)
import Drasil.Shared.LanguageRenderer.LanguagePolymorphic (OptionalSpace(..))
import Drasil.Shared.Helpers (toState, onStateValue, onStateList, on2StateValues,
  emptyIfEmpty, vibcat, getInnerType)
import Drasil.Shared.State (MS, VS, FS, lensGStoFS, lensFStoMS, lensMStoVS,
  revFiles, setFileType, setModuleName, getMainDoc, currParameters)

import Data.Composition ((.:))
import Data.List (intercalate)
import Control.Lens ((^.))
import qualified Control.Lens as L
import Control.Lens.Zoom (zoom)
import Control.Monad.State (modify)
import qualified Control.Monad.State as M

import Drasil.FileHandling.Legacy (indent)
import Prelude hiding (break,print,sin,cos,tan,floor,(<>))
import qualified Prelude as P ((<>))
import Text.PrettyPrint.HughesPJ (Doc, empty, isEmpty, text, (<>), (<+>), vcat,
  hcat, parens, brackets, braces, equals, quotes, punctuate, render)

newtype MatlabProg = MLProg {mlProg :: ProgData}
newtype MatlabFile = MLFile {mlFile :: FileData}
newtype MatlabMod = MLMod {mlMod  :: ModData}
newtype MatlabMethod = MLMthd {mlMethod :: MethodData}
newtype MatlabVisibility = MLVis {mlVis :: Doc}
newtype MatlabParam = MLParam {mlParam :: ParamData}
newtype MatlabBody = MLBody {mlBody :: Doc}
newtype MatlabBlock = MLBlock {mlBlock :: Doc}
newtype MatlabStatement = MLStmt {mlStmt :: (Doc, Terminator)}
newtype MatlabVar = MLVar {mlVar :: VarData}
newtype MatlabScope = MLScp {mlScp :: ScopeData}
newtype MatlabVal = MLVal {mlVal :: ValData}
newtype MatlabBinder = MLBind {mlBind :: BinderD}
newtype MatlabType = MLType {mlType :: TypeData}

instance ProcProg MatlabProg MatlabFile MatlabMod MatlabMethod MatlabVisibility MatlabParam MatlabBody MatlabBlock MatlabStatement MatlabVar MatlabScope MatlabVal MatlabBinder MatlabType

instance ProgramSym MatlabProg MatlabFile where
  prog n st files = do
    fs <- mapM (zoom lensGStoFS) files
    modify revFiles
    pure $ (MLProg . progD n st) (fmap mlFile fs)

instance CommonRenderSym MatlabMethod MatlabVisibility MatlabParam MatlabBody MatlabBlock MatlabStatement MatlabVar MatlabScope MatlabVal MatlabBinder MatlabType
instance ProcRenderSym MatlabFile MatlabMod MatlabMethod MatlabVisibility MatlabParam MatlabBody MatlabBlock MatlabStatement MatlabVar MatlabScope MatlabVal MatlabBinder MatlabType

instance FileSym MatlabFile MatlabMod where
  fileDoc m = do
    modify (setFileType Combined)
    A.fileDoc mlExt m
  docMod = A.docMod mlExt

instance RenderFile MatlabFile MatlabMod MatlabStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    MLFile . R.commentedMod (mlFile fl) <$> cmt'
  fileFromData = A.fileFromData (\f -> MLFile . fileD f . mlMod)

instance ImportSym MatlabStatement where
  langImport _ = MLStmt (empty, Empty)
  modImport _ = MLStmt (empty, Empty)

instance BodySym MatlabBody MatlabBlock where
  body = onStateList (MLBody . R.body . fmap mlBlock)
  addComments s = onStateValue
    (MLBody . R.addComments s mlCmtStart . mlBody)

instance RenderBody MatlabBody where
  multiBody = fmap MLBody . G.multiBody

instance BodyElim MatlabBody where
  body = mlBody

instance BlockSym MatlabBlock MatlabStatement where
  block = fmap MLBlock . G.block

instance RenderBlock MatlabBlock where
  multiBlock = fmap MLBlock . G.multiBlock

instance BlockElim MatlabBlock where
  block = mlBlock

instance TypeSym MatlabType where
  bool = mlTy Boolean "logical"
  int = mlTy Integer "int"
  float = mlTy Float "double"
  double = mlTy Double "double"
  char = mlTy Char "char"
  string = mlTy String "string"
  infile = mlTy InFile "file"
  outfile = mlTy OutFile "file"
  referenceType = id -- Ignore reference types in "high-level" langauges for now; later on think about using boxed/unboxed types
  listType = mlListType
  setType = listType
  arrayType = listType -- Treat arrays and lists the same, as in Julia/Python
  innerType = A.innerType
  funcType = CS.funcType
  void = mlTy Void "void"

instance TypeElim MatlabType where
  getCodeType = cType . mlType

instance TypeString MatlabType where
  getTypeString = typeString . mlType

instance InternalTypeElim MatlabType where
  type' = typeDoc . mlType

instance RenderType MatlabType where
  multiType ts = do
    typs <- sequence ts
    let mt = intercalate ", " $ fmap getTypeString typs
    typeFromData Void mt (text mt)
  typeFromData t s d = pure $ MLType $ td t s d

instance ScopeSym MatlabScope where
  global = MLScp $ sd Global
  mainFn = global
  local = MLScp G.local

instance ScopeElim MatlabScope where
  scopeData = id

instance VariableSym MatlabVar MatlabType where
  var = G.var
  constant = var
  extVar = CS.extVar

instance VariableElim MatlabVar MatlabType where
  variableName = varName . mlVar
  variableType = MLType . varType . mlVar

instance InternalVarElim MatlabVar where
  variableBind = varBind . mlVar
  variable = varDoc . mlVar

instance RenderVariable MatlabVar MatlabType where
  varFromData b n t' d = do
    t <- t'
    toState $ (MLVar .: vard b n) (mlType t) d

instance ValueSym MatlabVal MatlabType where
  valueType = MLType . valType . mlVal

instance Argument MatlabVal where
  pointerArg = id

instance Literal MatlabVal MatlabType where
  litTrue = C.litTrue
  litFalse = C.litFalse
  litChar = G.litChar quotes
  litDouble = G.litDouble
  litFloat f = mkStateVal float (text $ show (realToFrac f :: Double))
  litInt = G.litInt
  litString = G.litString
  litArray = litList
  litList = mlLitList
  litSet = CP.litSet id brackets

instance MathConstant MatlabVal where
  pi = mkStateVal double (text "pi")

instance VariableValue MatlabVar MatlabVal where
  valueOf = G.valueOf

instance CommandLineArgs MatlabVal where
  -- Args come in through the entry function's varargin (1-based, cell-indexed).
  arg n = mlArg (litInt (n + 1))
  argsList = mkStateVal (arrayType string) (text "varargin")
  argExists = CP.argExists

instance NumericExpression MatlabVal where
  (#~) = unExpr' G.negateOp
  (#/^) = unExpr $ unOpPrec R.sqrt
  (#|) = unExpr $ unOpPrec R.abs
  (#+) = binExpr G.plusOp
  (#-) = binExpr G.minusOp
  (#*) = binExpr G.multOp
  (#/) = binExpr G.divideOp
  (#%) = binExpr' $ multPrec "mod"
  (#^) = binExpr $ powerPrec "^"
  log = unExpr $ unOpPrec R.log10
  ln = unExpr $ unOpPrec R.log
  exp = unExpr $ unOpPrec R.exp
  sin = unExpr $ unOpPrec R.sin
  cos = unExpr $ unOpPrec R.cos
  tan = unExpr $ unOpPrec R.tan
  csc = G.csc
  sec = G.sec
  cot = G.cot
  arcsin = unExpr $ unOpPrec R.asin
  arccos = unExpr $ unOpPrec R.acos
  arctan = unExpr $ unOpPrec R.atan
  floor = unExpr $ unOpPrec R.floor
  ceil = unExpr $ unOpPrec R.ceil

instance BooleanExpression MatlabVal where
  (?!) = typeUnExpr (unOpPrec "~") bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison MatlabVal where
  (?<) = typeBinExpr G.lessOp bool
  (?<=) = typeBinExpr G.lessEqualOp bool
  (?>) = typeBinExpr G.greaterOp bool
  (?>=) = typeBinExpr G.greaterEqualOp bool
  (?==) = mlEqOp False
  (?!=) = mlEqOp True

instance ValueExpression MatlabVar MatlabVal MatlabBinder MatlabType where
  inlineIf = mlInlineIf
  funcAppMixedArgs = G.funcAppMixedArgs
  extFuncAppMixedArgs _ = G.funcAppMixedArgs
  libFuncAppMixedArgs _ = G.funcAppMixedArgs
  lambda = G.lambda mlLambda
  notNull v = (?!) $ funcApp "isempty" bool [v]

instance RenderValue MatlabVar MatlabVal MatlabType where
  inputFunc = funcApp "input" string [litString "", litString "s"]
  printFunc = mlPrintFunc
  printLnFunc = mlPrintFunc
  printFileFunc _ = mlPrintFunc
  printFileLnFunc _ = mlPrintFunc
  cast = mlCast
  call = G.call equals
  valFromData p i t' d = do
    t <- t'
    toState $ (MLVal .: vd p i) (mlType t) d

instance ValueElim MatlabVal where
  valuePrec = valPrec . mlVal
  valueInt = valInt . mlVal
  value = val . mlVal

instance IndexTranslator MatlabVal where
  intToIndex = CP.intToIndex'
  indexToInt = CP.indexToInt'

instance Reference MatlabVal where
  makeRef = id
  maybeDeref = id

instance Array MatlabVar MatlabVal where
  arrayElem = mlArrayElem
  arrayLength = listSize
  arrayCopy = id

instance List MatlabVal where
  listSize = CS.listSize "length"   -- length(v)
  listAccess = G.listAccess
  listAccessFromEnd v n = do
    v' <- v
    n' <- n
    let t = innerType $ pure $ valueType v'
        innerCt = getInnerType $ cType $ mlType $ valueType v'
        idx = case RC.valueInt n' of
          Just 0  -> text "end"
          _       -> text "end" <+> text "-" <+> RC.value n'
    mkStateVal t (RC.value v' <> mlCellWrap innerCt idx)
  indexOf lst v = funcApp "find" int [lst ?== v, litInt 1] #- litInt 1

instance ListStatement MatlabStatement MatlabVal where
  listAdd = mlListAdd
  listAppend lst = listSet lst (listSize lst)
  listSet = mlListSet

instance Set MatlabVal where
  contains s e = funcApp "ismember" bool [e, s]
  setAdd s e = funcApp "union" void [s, litList int [e]]
  setRemove s e = funcApp "setdiff" void [s, litList int [e]]
  setUnion a b = funcApp "union" void [a, b]

instance NativeVectorType MatlabType where
  vecType = listType

instance NativeVector MatlabVal MatlabType where
  litVec = litList
  vecScale = binExpr G.multOp           -- s * v
  vecAdd   = binExpr G.plusOp           -- a + b
  vecIndex = mlVecIndex               -- a(1) / a(i + 1)
  vecDot a b = funcApp "dot" double [a, b]   -- dot(a, b)
  vecMag a = funcApp "norm" double [a]       -- norm(a)
  vecUnit a = a #/ vecMag a                  -- a / norm(a)

instance InternalList MatlabBlock MatlabVar MatlabVal where
  listSlice' = M.listSlice

instance InternalListFunc MatlabVal MatlabType where
  listAccessFunc t v = do
    t' <- t
    iv <- intValue v
    funcFromData (mlListAccessFunc (cType (mlType t')) iv) (pure t')

mlListAccessFunc :: CodeType -> MatlabVal -> Doc
mlListAccessFunc ct v = mlCellWrap ct $ RC.value v

mlCellWrap :: CodeType -> Doc -> Doc
mlCellWrap String = braces
mlCellWrap _      = parens

instance BinderSym MatlabBinder MatlabType where
  binder nm tp = (MLBind . bindFormD nm) <$> fmap mlType tp

instance BinderElim MatlabBinder MatlabType where
  binderName = bindName . mlBind
  binderType = MLType . bindType . mlBind

instance InternalBinderElim MatlabBinder where
  binderElim = text . bindName . mlBind

instance RenderFunction MatlabType where
  funcFromData d = onStateValue $ (`fd` d) . mlType

instance FunctionElim MatlabType where
  functionType = MLType . fType

instance InternalAssignStmt MatlabStatement MatlabVar MatlabVal where
  multiAssign = CP.multiAssign brackets

instance InternalIOStmt MatlabStatement MatlabVal where
  printSt = mlPrint

instance InternalControlStmt MatlabStatement MatlabVal where
  multiReturn = CP.multiReturn id

instance RenderStatement MatlabStatement where
  loopStmt s' = do
    s <- s'
    stmtFromData (preStatement s) Empty

instance StatementElim MatlabStatement where
  statement = C.statement
  preStatement = fst . mlStmt

instance StatementTerm MatlabStatement where
  statementTerm = snd .  mlStmt

instance EmptyStatement MatlabStatement where
  emptyStmt = stmtFromData empty Empty

instance MultiStatement MatlabStatement where
  multi = onStateList (MLStmt . R.multiStmt . fmap mlStmt)

instance ValueStatement MatlabStatement MatlabVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (RC.value v) Semi

instance AssignStatement MatlabStatement MatlabVar MatlabVal where
  assign vr' v' = do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    stmtFromData (R.assign vr v) Semi
  (&-=) vr v = vr &= (valueOf vr #- v)
  (&+=) vr v = vr &= G.smartAdd (valueOf vr) v
  (&++) = M.increment1
  (&--) = M.decrement1

instance DeclStatement MatlabBody MatlabStatement MatlabVar MatlabScope MatlabVal where
  varDec v scp = CS.varDecDef (mlScp) v scp Nothing
  varDecDef v scp e = CS.varDecDef (mlScp) v scp (Just e)
  setDec = varDec
  setDecDef = varDecDef
  listDec _ = mlListDec
  listDecDef = CP.listDecDef
  arrayDec _ _ = varDec
  arrayDecDef = listDecDef
  constDecDef = varDecDef
  funcDecDef vr' scp ps b = do
    vr <- zoom lensMStoVS vr'
    G.varDecInit (mlScp) vr scp
    s <- M.get
    f <- function (variableName vr) private (pure $ variableType vr) (param <$> ps) b
    modify (L.set currParameters (s ^. currParameters))
    stmtFromData (RC.method f) Empty

instance PrintConsole MatlabStatement MatlabVal where
  print = G.print False Nothing printFunc
  printLn = G.print True Nothing printLnFunc
  printStr = G.print False Nothing printFunc . litString
  printStrLn = G.print True Nothing printLnFunc . litString

instance ReadConsole MatlabStatement MatlabVar where
  getInput = mlInput inputFunc
  discardInput = valStmt inputFunc

instance FileHandling MatlabStatement MatlabVar MatlabVal where
  openFileR f n = f &= funcApp "fopen" infile [n, litString "r"]
  openFileW f n = f &= funcApp "fopen" outfile [n, litString "w"]
  openFileA f n = f &= funcApp "fopen" outfile [n, litString "a"]
  closeFile f = valStmt $ funcApp "fclose" void [f]

instance PrintFile MatlabStatement MatlabVal where
  printFile f = G.print False (Just f) printFunc
  printFileLn f = G.print True (Just f) printLnFunc
  printFileStr f = printFile f . litString
  printFileStrLn f = printFileLn f . litString

instance ReadFile MatlabStatement MatlabVar MatlabVal where
  getFileInput f = mlInput (mlReadLine f)
  discardFileInput f = valStmt (mlReadLine f)
  getFileInputLine = getFileInput
  discardFileLine = discardFileInput
  getFileInputAll = mlReadAllLines

instance StringStatement MatlabStatement MatlabVar MatlabVal where
  stringSplit d vnew s = vnew &= funcApp "strsplit" (listType string) [s, litString [d]]
  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement MatlabStatement MatlabVar MatlabVal where
  inOutCall = CP.inOutCall funcApp
  extInOutCall m = CP.inOutCall (extFuncApp m)

instance CommentStatement MatlabStatement where
  comment c = stmtFromData (R.comment c mlCmtStart) Empty

instance ControlStatement MatlabBody MatlabStatement MatlabVar MatlabVal where
  break = stmtFromData R.break Empty
  continue = stmtFromData R.continue Empty
  -- MATLAB has no `return <expr>`: a function returns by assigning its named
  -- output, so a return becomes `result = <value>;`.
  returnStmt v' = do
    v <- zoom lensMStoVS v'
    var mlRet (toState (valueType v)) &= v'
  throw errMsg = valStmt $ funcApp "error" void [litString errMsg]
  ifCond cs eBody = do
    let condPair (v, b) = on2StateValues
          (\val bd -> (RC.value val, RC.body bd)) (zoom lensMStoVS v) b
    condPair' <- traverse condPair cs
    elseSec <- onStateValue (\bd -> emptyIfEmpty (RC.body bd) (RC.body bd)) eBody
    stmtFromData
      (G.ifCond id empty (OSpace empty) mlElseIf empty mlEnd condPair' elseSec)
      Empty
  switch = switchAsIf
  ifExists = M.ifExists
  for initS cond updateS b = do
    i <- initS
    c <- zoom lensMStoVS cond
    u <- updateS
    bd <- b
    stmtFromData (vcat [
      statement i,
      text "while" <+> RC.value c,
      indent (RC.body bd),
      indent (statement u),
      mlEnd]) Empty
  forRange i initv finalv stepv = forEach i (mlRange initv finalv stepv)
  forEach i' v' b' = do
    i <- zoom lensMStoVS i'
    v <- zoom lensMStoVS v'
    b <- b'
    stmtFromData (mlForEach i v b) Empty
  while val' bod' = do
    val <- zoom lensMStoVS val'
    bod <- bod'
    stmtFromData
      (C.while id empty mlEnd (RC.value val) (RC.body bod))
      Empty
  tryCatch try' catch' = do
    try <- try'
    catch <- catch'
    stmtFromData (mlTryCatch try catch) Empty
  assert cond errMsg = valStmt $ funcApp "assert" void [cond, errMsg]

instance VisibilitySym MatlabVisibility where
  private = MLVis empty
  public = MLVis empty

instance RenderVisibility MatlabVisibility where
  visibilityFromData _ = MLVis

instance VisibilityElim MatlabVisibility where
  visibility = mlVis

instance MethodTypeSym MatlabType where
  mType = zoom lensMStoVS

instance ParameterSym MatlabParam MatlabVar where
  -- A MATLAB parameter is just the variable name.
  param = G.param mlParam'
  pointerParam = param

instance RenderParam MatlabParam MatlabVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    pure $ (MLParam .: pd) (mlVar v) d

instance ParamElim MatlabParam MatlabType where
  parameterName = variableName . MLVar . paramVar . mlParam
  parameterType = variableType . MLVar . paramVar . mlParam
  parameter = paramDoc . mlParam

instance MethodSym MatlabMethod MatlabVisibility MatlabParam MatlabBody MatlabVar MatlabType where
  docMain = mainFunction
  function = A.function
  mainFunction = CP.mainBody
  docFunc = G.docFunc CP.functionDoc

  -- MATLAB returns values through the output list in the header
  -- (function [outs] = name(ins)), not through a return statement, so we build
  -- the method directly instead of reusing the shared inOutFunc machinery.
  inOutFunc n _ ins outs both b = do
    pms  <- mapM param (both P.<> ins)
    rets <- mapM (zoom lensMStoVS) (both P.<> outs)
    bod  <- b
    pure $  MLMthd $ mthd n $ mlFuncDoc n (RC.variable <$> rets) pms (RC.body bod)
  docInOutFunc n s = CP.docInOutFunc' CP.functionDoc (inOutFunc n s)

instance RenderMethod MatlabMethod MatlabStatement where
  commentedFunc cmt' f' = do
    f <- f'
    cmt <- cmt'
    pure $ MLMthd $ updateMthd (mlMethod f) (R.commentedItem (statement cmt))
  mthdFromData _ d = pure $ MLMthd $ mthd "" d

instance ProcRenderMethod MatlabMethod MatlabVisibility MatlabParam MatlabBody MatlabType where
  intFunc _ n _ t ps b = do
    pms <- sequence ps
    tp  <- t
    bod <- b
    let outs = [text mlRet | cType (mlType tp) /= Void]
    pure $ MLMthd $ mthd n $ mlFuncDoc n outs pms (RC.body bod)

instance MethodElim MatlabMethod where
  method = mthdDoc . mlMethod

instance ModuleSym MatlabMod MatlabMethod where
  buildModule n _ fs = modFromData n (do
    fns <- mapM (zoom lensFStoMS) fs
    entryFn <- mlMainFunc n
    let fnDocs = vibcat (RC.method <$> fns)
        content = vibcat (filter (not . isEmpty) [entryFn, fnDocs])
    case fns of
      (f:_) | isEmpty entryFn -> modify (setModuleName (mthdName (mlMethod f)))
      _                       -> pure ()
    pure $ emptyIfEmpty content content)

instance RenderMod MatlabMod where
  modFromData n = A.modFromData n (MLMod . md n)
  updateModuleDoc f = MLMod . updateMod f . mlMod

instance ModuleElim MatlabMod where
  module' = modDoc . mlMod

instance BlockCommentSym MatlabStatement where
  blockComment lns = mlLineCmt lns
  docComment = onStateValue mlLineCmt

-- convenience
mlName, mlVersion :: String
mlName = "MATLAB"
mlVersion = "R2024b"

stmtFromData :: Doc -> Terminator -> MS (MatlabStatement)
stmtFromData d t = pure $ MLStmt (d, t)

-- | MATLAB source file extension.
mlExt :: String
mlExt = "m"

-- | Name of the implicit output variable a value-returning function assigns to.
mlRet :: String
mlRet = "result"

-- | Makes a MATLAB type. Only the 'CodeType' tag is used (internally); the
--   name is never written out, since MATLAB code has no type annotations.
mlTy :: CodeType -> String -> VS (MatlabType)
mlTy c s = typeFromData c s (text s)

-- | A MATLAB parameter renders as just the variable name.
mlParam' :: MatlabVar -> Doc
mlParam' = RC.variable

-- | Renders a MATLAB function: @function [outs] = name(ins) ... end@.
--   With no outputs the @[outs] =@ part is dropped; with a single output the
--   brackets are dropped (@function out = name(ins)@).
mlFuncDoc :: Label -> [Doc] -> [MatlabParam] -> Doc -> Doc
mlFuncDoc n outs pms bod =
  vcat [text "function" <+> (retDoc <> text n) <> parens (R.parameterList pms),
        indent bod,
        text "end"]
  where retDoc = case outs of
          []  -> empty
          [o] -> o <+> equals <> text " "
          os  -> brackets (hcat (punctuate (text ", ") os)) <+> equals <> text " "

-- Comments
mlCmtStart :: Doc
mlCmtStart = text "%"

-- | Makes a MATLAB comment. Every line starts with %.
--   (We avoid %{ %} blocks: those need the markers alone on a line.)
mlLineCmt :: [String] -> MatlabStatement
mlLineCmt lns = MLStmt ((vcat . fmap ((mlCmtStart <+>) . text)) lns, Empty)

-- | A stand-in print function. mlPrint never uses it, but it must be a real
--   value so the print methods type-check.
mlPrintFunc :: VS (MatlabVal)
mlPrintFunc = mkStateVal void (text "fprintf")

-- | Gets a command-line argument: argv(){n}.
--   (Octave keeps the args in a cell, so we index with {}.)
-- | Wraps the main body as the entry function: @function <name>(varargin) ...
--   end@. Empty if there is no main body.
mlMainFunc :: Label -> FS Doc
mlMainFunc n = do
  b <- getMainDoc
  pure $ emptyIfEmpty b $ vcat
    [text "function" <+> text n <> parens (text "varargin"),
     indent b,
     text "end"]

mlArg :: VS (MatlabVal) -> VS (MatlabVal)
mlArg n' = do
  n <- n'
  s <- string
  mkVal s (text "varargin" <> braces (RC.value n))

-- | Indexes into a vector. MATLAB is 1-indexed while GOOL is 0-indexed, so the
--   index is translated with 'intToIndex' (which folds constants, e.g. @a(1)@
--   for index 0, and yields @a(i + 1)@ for a variable @i@).
mlVecIndex
  :: VS (MatlabVal) -> VS (MatlabVal) -> VS (MatlabVal)
mlVecIndex v' i' = do
  v <- v'
  i <- intToIndex i'
  d <- double
  mkVal d (RC.value v <> parens (RC.value i))

-- | A list/vector type. MATLAB never writes types, so only the underlying
--   'CodeType' matters; arrays and lists share this native vector type.
mlListType :: VS (MatlabType) -> VS (MatlabType)
mlListType t' = do
  t <- t'
  mlTy (List $ getCodeType t) "vector"

-- | A vector literal, rendered as a MATLAB row vector.
mlLitList
  :: VS (MatlabType) -> [VS (MatlabVal)] -> VS (MatlabVal)
mlLitList t es = do
  elems <- sequence es
  mkStateVal (listType t) (brackets (valueList elems))

-- | Reads one line from a file as text: fgetl(f).
mlReadLine :: VS (MatlabVal) -> VS (MatlabVal)
mlReadLine f = funcApp "fgetl" string [f]

-- | Reads a value into v. Numbers go through str2double; text is kept as-is.
--   The type of v says which one to use.
mlInput
  :: VS (MatlabVal)
  -> VS (MatlabVar)
  -> MS (MatlabStatement)
mlInput inSrc v = v &= (v >>= mlInput' . getCodeType . variableType)
  where mlInput' Integer = funcApp "str2double" int [inSrc]
        mlInput' Float   = funcApp "str2double" float [inSrc]
        mlInput' Double  = funcApp "str2double" double [inSrc]
        mlInput' String  = inSrc
        mlInput' _ = error "Attempt to read a value of unreadable type"

-- | Prints a value: fprintf([fid, ]'fmt', value). The format is %s for text
--   and %g for numbers. A line-print adds \n. A file handle, if given, comes
--   first. (We always use fprintf, so the print-function argument is ignored.)
mlPrint
  :: Bool
  -> Maybe (VS (MatlabVal))
  -> VS (MatlabVal)
  -> VS (MatlabVal)
  -> MS (MatlabStatement)
mlPrint newLn f' _ v' = do
  v  <- zoom lensMStoVS v'
  mf <- traverse (zoom lensMStoVS) f'
  let fmt = case cType (valType (mlVal v)) of
              String -> "%s"
              Char   -> "%c"
              _      -> "%g"
      nl = if newLn then "\\n" else ""
      fileArg = maybe empty (\fv -> RC.value fv <> listSep') mf
  stmtFromData (text "fprintf" <>
    parens (fileArg <> text ("'" P.<> fmt P.<> nl P.<> "'") <> listSep' <> RC.value v))
    Semi

mlInlineIf
  :: VS (MatlabVal)
  -> VS (MatlabVal)
  -> VS (MatlabVal)
  -> VS (MatlabVal)
mlInlineIf c' v1' v2' = do
  c <- c'
  v1 <- v1'
  v2 <- v2'
  mkStateVal (toState $ valueType v1)
    (parens (parens (RC.value c) <+> text ".*" <+> parens (RC.value v1)
    <+> text "+ ~" <> parens (RC.value c) <+> text ".*" <+> parens (RC.value v2)))

mlCast
  :: VS (MatlabType)
  -> VS (MatlabVal)
  -> VS (MatlabVal)
mlCast t' v' = do
  t <- t'
  v <- v'
  let vTp = getCodeType $ valueType v
      tTp = getCodeType t
      rv  = pure v
      rt  = pure t
  case (vTp, tTp) of
    (String, Integer) -> funcApp "str2double" rt [rv]
    (String, Float)   -> funcApp "str2double" rt [rv]
    (String, Double)  -> funcApp "str2double" rt [rv]
    (String, Boolean) -> funcApp "logical" rt [funcApp "str2double" double [rv]]
    (_,      String)  -> funcApp "num2str" rt [rv]
    (_,      Char)    -> funcApp "char" rt [rv]
    _                 -> pure v

mlEqOp
  :: Bool
  -> VS (MatlabVal)
  -> VS (MatlabVal)
  -> VS (MatlabVal)
mlEqOp neg v1' v2' = do
  v1 <- v1'
  v2 <- v2'
  t  <- bool
  let tp = getCodeType (valueType v1)
      d  = text "strcmp" <> parens (RC.value v1 <> listSep' <> RC.value v2)
      strDoc = if neg then text "~" <> d else d
  case tp of
    String -> mkVal t strDoc
    _      -> if neg then typeBinExpr (compEqualPrec "~=") bool (pure v1) (pure v2)
                     else typeBinExpr G.equalOp bool (pure v1) (pure v2)

mlListDec
  :: VS (MatlabVar)
  -> MatlabScope
  -> MS (MatlabStatement)
mlListDec v scp = do
  vr <- zoom lensMStoVS v
  let emptyInit = case getCodeType (variableType vr) of
        List String -> braces empty
        _           -> brackets empty
  CS.varDecDef mlScp (pure vr) scp
    (Just (mkStateVal (toState $ variableType vr) emptyInit))

mlReadAllLines
  :: VS (MatlabVal)
  -> VS (MatlabVar)
  -> MS (MatlabStatement)
mlReadAllLines f v = do
  let var_line = var "mlLine" string
      v_line   = valueOf var_line
      readLine = funcApp "fgetl" string [f]
      cond     = funcApp "ischar" bool [v_line]
  multi [var_line &= readLine,
    while cond (bodyStatements
      [listAppend (valueOf v) v_line,
       var_line &= readLine])]

mlEnd, mlElseIf :: Doc
mlEnd = text "end"
mlElseIf = text "elseif"

mlForEach
  :: (CommonRenderSym mthd vis param bod block stmt var scope val binder typ)
  => var -> val -> bod -> Doc
mlForEach i lstVar b = vcat [
  text "for" <+> RC.variable i <+> equals <+> RC.value lstVar,
  indent $ RC.body b,
  mlEnd]

mlRange
  :: (CommonRenderSym mthd vis param bod block stmt var scope val binder typ)
  => VS val -> VS val -> VS val -> VS val
mlRange initv finalv stepv = do
  ini <- initv
  fin <- finalv
  stp <- stepv
  d <- double
  mkVal d (RC.value ini <> text ":" <> RC.value stp <> text ":" <> RC.value fin)

mlTryCatch
  :: (CommonRenderSym mthd vis param bod block stmt var scope val binder typ)
  => bod -> bod -> Doc
mlTryCatch tryB catchB = vcat [
  text "try",
  indent $ RC.body tryB,
  text "catch" <+> text "e",
  indent $ RC.body catchB,
  mlEnd]

mlArrayElem
  :: VS (MatlabVal)
  -> VS (MatlabVal)
  -> VS (MatlabVar)
mlArrayElem arr' i' = do
  i <- intToIndex i'
  arr <- arr'
  mkStateVar (render $ RC.value arr) (A.innerType $ pure $ valueType arr)
    (RC.value arr <> parens (RC.value i))

mlListAdd
  :: VS (MatlabVal)
  -> VS (MatlabVal)
  -> VS (MatlabVal)
  -> MS (MatlabStatement)
mlListAdd lst' idx' val' = do
  lst <- zoom lensMStoVS lst'
  idx <- zoom lensMStoVS (intToIndex idx')
  v   <- zoom lensMStoVS val'
  let lstDoc = RC.value lst
      idxDoc = RC.value idx
      valDoc = RC.value v
      lvar = mkStateVar (render lstDoc) (toState $ valueType lst) lstDoc
  lvar &= mkStateVal (toState $ valueType lst)
    (brackets (lstDoc <> parens (text "1:" <> parens (idxDoc <+> text "- 1"))
     <> text "," <+> valDoc
     <> text "," <+> lstDoc <> parens (idxDoc <> text ":end")))

mlListSet
  :: VS (MatlabVal)
  -> VS (MatlabVal)
  -> VS (MatlabVal)
  -> MS (MatlabStatement)
mlListSet lst' idx' val' = do
  lst <- zoom lensMStoVS lst'
  idx <- zoom lensMStoVS (intToIndex idx')
  let wrap = case getCodeType (valueType lst) of
        List t -> mlCellWrap t
        _      -> parens
      lvar = mkStateVar (render $ RC.value lst)
               (A.innerType $ pure $ valueType lst)
               (RC.value lst <> wrap (RC.value idx))
  lvar &= val'

mlLambda
  :: (InternalBinderElim binder)
  => [binder] -> MatlabVal -> Doc
mlLambda ps ex = text "@" <> parens (binderList ps) <+> RC.value ex
