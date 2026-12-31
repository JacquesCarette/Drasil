-- | The logic to render MATLAB code is contained in this module.
module Drasil.GProc.LanguageRenderer.MatlabRenderer (
  -- * MATLAB Code Configuration -- defines syntax of all MATLAB code
  MatlabCode(..), mlProg, mlName, mlVersion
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
import Drasil.Shared.Helpers (toCode, toState, onCodeValue, onStateValue,
  onCodeList, onStateList, on2CodeValues, on2StateValues, emptyIfEmpty, vibcat,
  getInnerType)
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

newtype MatlabCode a = MLC {unMLC :: a} deriving Functor

instance Applicative MatlabCode where
  pure = MLC
  (MLC f) <*> (MLC x) = MLC (f x)

instance Monad MatlabCode where
  MLC x >>= f = f x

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

instance ProcProg MatlabCode MatlabProg MatlabFile MatlabMod MatlabMethod MatlabVisibility MatlabParam MatlabBody MatlabBlock MatlabStatement MatlabVar MatlabScope MatlabVal MatlabBinder MatlabType

instance ProgramSym MatlabCode MatlabProg MatlabFile where
  prog n st files = do
    fs <- mapM (zoom lensGStoFS) files
    modify revFiles
    pure $ onCodeList (MLProg . progD n st) (fmap (fmap mlFile) fs)

instance CommonRenderSym MatlabCode MatlabMethod MatlabVisibility MatlabParam MatlabBody MatlabBlock MatlabStatement MatlabVar MatlabScope MatlabVal MatlabBinder MatlabType
instance ProcRenderSym MatlabCode MatlabFile MatlabMod MatlabMethod MatlabVisibility MatlabParam MatlabBody MatlabBlock MatlabStatement MatlabVar MatlabScope MatlabVal MatlabBinder MatlabType

instance FileSym MatlabCode MatlabFile MatlabMod where
  fileDoc m = do
    modify (setFileType Combined)
    A.fileDoc mlExt m
  docMod = A.docMod mlExt

instance RenderFile MatlabCode MatlabFile MatlabMod MatlabStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    pure . MLFile . R.commentedMod (mlFile $ unMLC fl) <$> cmt'
  fileFromData = A.fileFromData (onCodeValue . (\f -> MLFile . fileD f . mlMod))

instance ImportSym MatlabCode MatlabStatement where
  langImport _ = toCode $ MLStmt (empty, Empty)
  modImport _ = toCode $ MLStmt (empty, Empty)

instance BodySym MatlabCode MatlabBody MatlabBlock where
  body = onStateList (onCodeList (MLBody . R.body . fmap mlBlock))
  addComments s = onStateValue
    (onCodeValue (MLBody . R.addComments s mlCmtStart . mlBody))

instance RenderBody MatlabCode MatlabBody where
  multiBody = fmap (fmap MLBody) . G.multiBody

instance BodyElim MatlabCode MatlabBody where
  body = mlBody . unMLC

instance BlockSym MatlabCode MatlabBlock MatlabStatement where
  block = fmap (fmap MLBlock) . G.block

instance RenderBlock MatlabCode MatlabBlock where
  multiBlock = fmap (fmap MLBlock) . G.multiBlock

instance BlockElim MatlabCode MatlabBlock where
  block = mlBlock . unMLC

instance TypeSym MatlabCode MatlabType where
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

instance TypeElim MatlabCode MatlabType where
  getCodeType = cType . mlType . unMLC

instance TypeString MatlabCode MatlabType where
  getTypeString = typeString . mlType . unMLC

instance InternalTypeElim MatlabCode MatlabType where
  type' = typeDoc . mlType . unMLC

instance RenderType MatlabCode MatlabType where
  multiType ts = do
    typs <- sequence ts
    let mt = intercalate ", " $ fmap getTypeString typs
    typeFromData Void mt (text mt)
  typeFromData t s d = pure $ pure $ MLType $ td t s d

instance ScopeSym MatlabCode MatlabScope where
  global = pure $ MLScp $ sd Global
  mainFn = global
  local = fmap MLScp G.local

instance ScopeElim MatlabCode MatlabScope where
  scopeData = unMLC

instance VariableSym MatlabCode MatlabVar MatlabType where
  var = G.var
  constant = var
  extVar = CS.extVar

instance VariableElim MatlabCode MatlabVar MatlabType where
  variableName = varName . mlVar . unMLC
  variableType = onCodeValue (MLType . varType . mlVar)

instance InternalVarElim MatlabCode MatlabVar where
  variableBind = varBind . mlVar . unMLC
  variable = varDoc . mlVar . unMLC

instance RenderVariable MatlabCode MatlabVar MatlabType where
  varFromData b n t' d = do
    t <- t'
    toState $ on2CodeValues (MLVar .: vard b n) (fmap mlType t) (toCode d)

instance ValueSym MatlabCode MatlabVal MatlabType where
  valueType v = MLType . valType . mlVal <$> v

instance Argument MatlabCode MatlabVal where
  pointerArg = id

instance Literal MatlabCode MatlabVal MatlabType where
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

instance MathConstant MatlabCode MatlabVal where
  pi = mkStateVal double (text "pi")

instance VariableValue MatlabCode MatlabVar MatlabVal where
  valueOf = G.valueOf

instance CommandLineArgs MatlabCode MatlabVal where
  -- Args come in through the entry function's varargin (1-based, cell-indexed).
  arg n = mlArg (litInt (n + 1))
  argsList = mkStateVal (arrayType string) (text "varargin")
  argExists = CP.argExists

instance NumericExpression MatlabCode MatlabVal where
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

instance BooleanExpression MatlabCode MatlabVal where
  (?!) = typeUnExpr (unOpPrec "~") bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison MatlabCode MatlabVal where
  (?<) = typeBinExpr G.lessOp bool
  (?<=) = typeBinExpr G.lessEqualOp bool
  (?>) = typeBinExpr G.greaterOp bool
  (?>=) = typeBinExpr G.greaterEqualOp bool
  (?==) = mlEqOp False
  (?!=) = mlEqOp True

instance ValueExpression MatlabCode MatlabVar MatlabVal MatlabBinder MatlabType where
  inlineIf = mlInlineIf
  funcAppMixedArgs = G.funcAppMixedArgs
  extFuncAppMixedArgs _ = G.funcAppMixedArgs
  libFuncAppMixedArgs _ = G.funcAppMixedArgs
  lambda = G.lambda mlLambda
  notNull v = (?!) $ funcApp "isempty" bool [v]

instance RenderValue MatlabCode MatlabVar MatlabVal MatlabType where
  inputFunc = funcApp "input" string [litString "", litString "s"]
  printFunc = mlPrintFunc
  printLnFunc = mlPrintFunc
  printFileFunc _ = mlPrintFunc
  printFileLnFunc _ = mlPrintFunc
  cast = mlCast
  call = G.call equals
  valFromData p i t' d = do
    t <- t'
    toState $ on2CodeValues (MLVal .: vd p i) (fmap mlType t) (toCode d)

instance ValueElim MatlabCode MatlabVal where
  valuePrec = valPrec . mlVal . unMLC
  valueInt = valInt . mlVal . unMLC
  value = val . mlVal . unMLC

instance IndexTranslator MatlabCode MatlabVal where
  intToIndex = CP.intToIndex'
  indexToInt = CP.indexToInt'

instance Reference MatlabCode MatlabVal where
  makeRef = id
  maybeDeref = id

instance Array MatlabCode MatlabVar MatlabVal where
  arrayElem = mlArrayElem
  arrayLength = listSize
  arrayCopy = id

instance List MatlabCode MatlabVal where
  listSize = CS.listSize "length"   -- length(v)
  listAccess = G.listAccess unMLC
  listAccessFromEnd v n = do
    v' <- v
    n' <- n
    let t = innerType $ pure $ valueType v'
        innerCt = getInnerType $ cType $ unMLC $ mlType <$> valueType v'
        idx = case RC.valueInt n' of
          Just 0  -> text "end"
          _       -> text "end" <+> text "-" <+> RC.value n'
    mkStateVal t (RC.value v' <> mlCellWrap innerCt idx)
  indexOf lst v = funcApp "find" int [lst ?== v, litInt 1] #- litInt 1

instance ListStatement MatlabCode MatlabStatement MatlabVal where
  listAdd = mlListAdd
  listAppend lst = listSet lst (listSize lst)
  listSet = mlListSet

instance Set MatlabCode MatlabVal where
  contains s e = funcApp "ismember" bool [e, s]
  setAdd s e = funcApp "union" void [s, litList int [e]]
  setRemove s e = funcApp "setdiff" void [s, litList int [e]]
  setUnion a b = funcApp "union" void [a, b]

instance NativeVectorType MatlabCode MatlabType where
  vecType = listType

instance NativeVector MatlabCode MatlabVal MatlabType where
  litVec = litList
  vecScale = binExpr G.multOp           -- s * v
  vecAdd   = binExpr G.plusOp           -- a + b
  vecIndex = mlVecIndex               -- a(1) / a(i + 1)
  vecDot a b = funcApp "dot" double [a, b]   -- dot(a, b)
  vecMag a = funcApp "norm" double [a]       -- norm(a)
  vecUnit a = a #/ vecMag a                  -- a / norm(a)

instance InternalList MatlabCode MatlabBlock MatlabVar MatlabVal where
  listSlice' = M.listSlice

instance InternalListFunc MatlabCode MatlabVal MatlabType where
  listAccessFunc t v = do
    t' <- t
    iv <- intValue v
    funcFromData (mlListAccessFunc (cType (mlType $ unMLC t')) iv) (pure t')

mlListAccessFunc :: CodeType -> MatlabCode MatlabVal -> Doc
mlListAccessFunc ct v = mlCellWrap ct $ RC.value v

mlCellWrap :: CodeType -> Doc -> Doc
mlCellWrap String = braces
mlCellWrap _      = parens

instance BinderSym MatlabCode MatlabBinder MatlabType where
  binder nm tp = fmap (MLBind . bindFormD nm) <$> fmap (fmap mlType) tp

instance BinderElim MatlabCode MatlabBinder MatlabType where
  binderName = bindName . mlBind . unMLC
  binderType = onCodeValue (MLType . bindType . mlBind)

instance InternalBinderElim MatlabCode MatlabBinder where
  binderElim = text . bindName . mlBind . unMLC

instance RenderFunction MatlabCode MatlabType where
  funcFromData d = onStateValue $ onCodeValue ((`fd` d) . mlType)

instance FunctionElim MatlabCode MatlabType where
  functionType = onCodeValue (MLType . fType)

instance InternalAssignStmt MatlabCode MatlabStatement MatlabVar MatlabVal where
  multiAssign = CP.multiAssign brackets

instance InternalIOStmt MatlabCode MatlabStatement MatlabVal where
  printSt = mlPrint

instance InternalControlStmt MatlabCode MatlabStatement MatlabVal where
  multiReturn = CP.multiReturn id

instance RenderStatement MatlabCode MatlabStatement where
  loopStmt s' = do
    s <- s'
    stmtFromData (preStatement s) Empty

instance StatementElim MatlabCode MatlabStatement where
  statement = C.statement
  preStatement = fst . mlStmt . unMLC

instance StatementTerm MatlabCode MatlabStatement where
  statementTerm = snd .  mlStmt .unMLC

instance EmptyStatement MatlabCode MatlabStatement where
  emptyStmt = stmtFromData empty Empty

instance MultiStatement MatlabCode MatlabStatement where
  multi = onStateList (onCodeList (MLStmt . R.multiStmt . fmap mlStmt))

instance ValueStatement MatlabCode MatlabStatement MatlabVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (RC.value v) Semi

instance AssignStatement MatlabCode MatlabStatement MatlabVar MatlabVal where
  assign vr' v' = do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    stmtFromData (R.assign vr v) Semi
  (&-=) vr v = vr &= (valueOf vr #- v)
  (&+=) vr v = vr &= G.smartAdd (valueOf vr) v
  (&++) = M.increment1
  (&--) = M.decrement1

instance DeclStatement MatlabCode MatlabBody MatlabStatement MatlabVar MatlabScope MatlabVal where
  varDec v scp = CS.varDecDef (mlScp . unMLC) v scp Nothing
  varDecDef v scp e = CS.varDecDef (mlScp . unMLC) v scp (Just e)
  setDec = varDec
  setDecDef = varDecDef
  listDec _ = mlListDec
  listDecDef = CP.listDecDef
  arrayDec _ _ = varDec
  arrayDecDef = listDecDef
  constDecDef = varDecDef
  funcDecDef vr' scp ps b = do
    vr <- zoom lensMStoVS vr'
    G.varDecInit (mlScp . unMLC) vr scp
    s <- M.get
    f <- function (variableName vr) private (pure $ variableType vr) (param <$> ps) b
    modify (L.set currParameters (s ^. currParameters))
    stmtFromData (RC.method f) Empty

instance PrintConsole MatlabCode MatlabStatement MatlabVal where
  print = G.print False Nothing printFunc
  printLn = G.print True Nothing printLnFunc
  printStr = G.print False Nothing printFunc . litString
  printStrLn = G.print True Nothing printLnFunc . litString

instance ReadConsole MatlabCode MatlabStatement MatlabVar where
  getInput = mlInput inputFunc
  discardInput = valStmt inputFunc

instance FileHandling MatlabCode MatlabStatement MatlabVar MatlabVal where
  openFileR f n = f &= funcApp "fopen" infile [n, litString "r"]
  openFileW f n = f &= funcApp "fopen" outfile [n, litString "w"]
  openFileA f n = f &= funcApp "fopen" outfile [n, litString "a"]
  closeFile f = valStmt $ funcApp "fclose" void [f]

instance PrintFile MatlabCode MatlabStatement MatlabVal where
  printFile f = G.print False (Just f) printFunc
  printFileLn f = G.print True (Just f) printLnFunc
  printFileStr f = printFile f . litString
  printFileStrLn f = printFileLn f . litString

instance ReadFile MatlabCode MatlabStatement MatlabVar MatlabVal where
  getFileInput f = mlInput (mlReadLine f)
  discardFileInput f = valStmt (mlReadLine f)
  getFileInputLine = getFileInput
  discardFileLine = discardFileInput
  getFileInputAll = mlReadAllLines

instance StringStatement MatlabCode MatlabStatement MatlabVar MatlabVal where
  stringSplit d vnew s = vnew &= funcApp "strsplit" (listType string) [s, litString [d]]
  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement MatlabCode MatlabStatement MatlabVar MatlabVal where
  inOutCall = CP.inOutCall funcApp
  extInOutCall m = CP.inOutCall (extFuncApp m)

instance CommentStatement MatlabCode MatlabStatement where
  comment c = stmtFromData (R.comment c mlCmtStart) Empty

instance ControlStatement MatlabCode MatlabBody MatlabStatement MatlabVar MatlabVal where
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

instance VisibilitySym MatlabCode MatlabVisibility where
  private = pure $ MLVis empty
  public = pure $ MLVis empty

instance RenderVisibility MatlabCode MatlabVisibility where
  visibilityFromData _ = toCode . MLVis

instance VisibilityElim MatlabCode MatlabVisibility where
  visibility = mlVis . unMLC

instance MethodTypeSym MatlabCode MatlabType where
  mType = zoom lensMStoVS

instance ParameterSym MatlabCode MatlabParam MatlabVar where
  -- A MATLAB parameter is just the variable name.
  param = G.param mlParam'
  pointerParam = param

instance RenderParam MatlabCode MatlabParam MatlabVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    pure $ on2CodeValues (MLParam .: pd) (fmap mlVar v) (toCode d)

instance ParamElim MatlabCode MatlabParam MatlabType where
  parameterName = variableName . fmap (MLVar . paramVar . mlParam)
  parameterType = variableType . fmap (MLVar . paramVar . mlParam)
  parameter = paramDoc . mlParam . unMLC

instance MethodSym MatlabCode MatlabMethod MatlabVisibility MatlabParam MatlabBody MatlabVar MatlabType where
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
    pure $ pure $ MLMthd $ mthd n $ mlFuncDoc n (RC.variable <$> rets) pms (RC.body bod)
  docInOutFunc n s = CP.docInOutFunc' CP.functionDoc (inOutFunc n s)

instance RenderMethod MatlabCode MatlabMethod MatlabStatement where
  commentedFunc cmt' f' = do
    f <- f'
    cmt <- cmt'
    pure $ pure $ MLMthd $ updateMthd (mlMethod $ unMLC f) (R.commentedItem (statement cmt))
  mthdFromData _ d = pure $ pure $ MLMthd $ mthd "" d

instance ProcRenderMethod MatlabCode MatlabMethod MatlabVisibility MatlabParam MatlabBody MatlabType where
  intFunc _ n _ t ps b = do
    pms <- sequence ps
    tp  <- t
    bod <- b
    let outs = [text mlRet | cType (mlType $ unMLC tp) /= Void]
    pure $ pure $ MLMthd $ mthd n $ mlFuncDoc n outs pms (RC.body bod)

instance MethodElim MatlabCode MatlabMethod where
  method = mthdDoc . mlMethod . unMLC

instance ModuleSym MatlabCode MatlabMod MatlabMethod where
  buildModule n _ fs = modFromData n (do
    fns <- mapM (zoom lensFStoMS) fs
    entryFn <- mlMainFunc n
    let fnDocs = vibcat (RC.method <$> fns)
        content = vibcat (filter (not . isEmpty) [entryFn, fnDocs])
    case fns of
      (f:_) | isEmpty entryFn -> modify (setModuleName (mthdName (mlMethod $ unMLC f)))
      _                       -> pure ()
    pure $ emptyIfEmpty content content)

instance RenderMod MatlabCode MatlabMod where
  modFromData n = A.modFromData n (pure . MLMod . md n)
  updateModuleDoc f = onCodeValue (MLMod . updateMod f . mlMod)

instance ModuleElim MatlabCode MatlabMod where
  module' = modDoc . mlMod . unMLC

instance BlockCommentSym MatlabCode MatlabStatement where
  blockComment lns = toCode $ mlLineCmt lns
  docComment = onStateValue (toCode . mlLineCmt)

-- convenience
mlName, mlVersion :: String
mlName = "MATLAB"
mlVersion = "R2024b"

stmtFromData :: Doc -> Terminator -> MS (MatlabCode MatlabStatement)
stmtFromData d t = pure $ pure $ MLStmt (d, t)

-- | MATLAB source file extension.
mlExt :: String
mlExt = "m"

-- | Name of the implicit output variable a value-returning function assigns to.
mlRet :: String
mlRet = "result"

-- | Makes a MATLAB type. Only the 'CodeType' tag is used (internally); the
--   name is never written out, since MATLAB code has no type annotations.
mlTy :: CodeType -> String -> VS (MatlabCode MatlabType)
mlTy c s = typeFromData c s (text s)

-- | A MATLAB parameter renders as just the variable name.
mlParam' :: MatlabCode MatlabVar -> Doc
mlParam' = RC.variable

-- | Renders a MATLAB function: @function [outs] = name(ins) ... end@.
--   With no outputs the @[outs] =@ part is dropped; with a single output the
--   brackets are dropped (@function out = name(ins)@).
mlFuncDoc
  :: (ParamElim r param typ)
  => Label -> [Doc] -> [r param] -> Doc -> Doc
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
mlPrintFunc :: VS (MatlabCode MatlabVal)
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

mlArg :: VS (MatlabCode MatlabVal) -> VS (MatlabCode MatlabVal)
mlArg n' = do
  n <- n'
  s <- string
  mkVal s (text "varargin" <> braces (RC.value n))

-- | Indexes into a vector. MATLAB is 1-indexed while GOOL is 0-indexed, so the
--   index is translated with 'intToIndex' (which folds constants, e.g. @a(1)@
--   for index 0, and yields @a(i + 1)@ for a variable @i@).
mlVecIndex
  :: VS (MatlabCode MatlabVal) -> VS (MatlabCode MatlabVal) -> VS (MatlabCode MatlabVal)
mlVecIndex v' i' = do
  v <- v'
  i <- intToIndex i'
  d <- double
  mkVal d (RC.value v <> parens (RC.value i))

-- | A list/vector type. MATLAB never writes types, so only the underlying
--   'CodeType' matters; arrays and lists share this native vector type.
mlListType :: VS (MatlabCode MatlabType) -> VS (MatlabCode MatlabType)
mlListType t' = do
  t <- t'
  mlTy (List $ getCodeType t) "vector"

-- | A vector literal, rendered as a MATLAB row vector.
mlLitList
  :: VS (MatlabCode MatlabType) -> [VS (MatlabCode MatlabVal)] -> VS (MatlabCode MatlabVal)
mlLitList t es = do
  elems <- sequence es
  mkStateVal (listType t) (brackets (valueList elems))

-- | Reads one line from a file as text: fgetl(f).
mlReadLine :: VS (MatlabCode MatlabVal) -> VS (MatlabCode MatlabVal)
mlReadLine f = funcApp "fgetl" string [f]

-- | Reads a value into v. Numbers go through str2double; text is kept as-is.
--   The type of v says which one to use.
mlInput
  :: VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVar)
  -> MS (MatlabCode MatlabStatement)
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
  -> Maybe (VS (MatlabCode MatlabVal))
  -> VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
  -> MS (MatlabCode MatlabStatement)
mlPrint newLn f' _ v' = do
  v  <- zoom lensMStoVS v'
  mf <- traverse (zoom lensMStoVS) f'
  let fmt = case cType (valType (mlVal $ unMLC v)) of
              String -> "%s"
              Char   -> "%c"
              _      -> "%g"
      nl = if newLn then "\\n" else ""
      fileArg = maybe empty (\fv -> RC.value fv <> listSep') mf
  stmtFromData (text "fprintf" <>
    parens (fileArg <> text ("'" P.<> fmt P.<> nl P.<> "'") <> listSep' <> RC.value v))
    Semi

mlInlineIf
  :: VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
mlInlineIf c' v1' v2' = do
  c <- c'
  v1 <- v1'
  v2 <- v2'
  mkStateVal (toState $ valueType v1)
    (parens (parens (RC.value c) <+> text ".*" <+> parens (RC.value v1)
    <+> text "+ ~" <> parens (RC.value c) <+> text ".*" <+> parens (RC.value v2)))

mlCast
  :: VS (MatlabCode MatlabType)
  -> VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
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
  -> VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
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
  :: VS (MatlabCode MatlabVar)
  -> MatlabCode MatlabScope
  -> MS (MatlabCode MatlabStatement)
mlListDec v scp = do
  vr <- zoom lensMStoVS v
  let emptyInit = case getCodeType (variableType vr) of
        List String -> braces empty
        _           -> brackets empty
  CS.varDecDef unMLC (pure vr) (fmap mlScp scp)
    (Just (mkStateVal (toState $ variableType vr) emptyInit))

mlReadAllLines
  :: VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVar)
  -> MS (MatlabCode MatlabStatement)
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
  :: (CommonRenderSym r mthd vis param bod block stmt var scope val binder typ)
  => r var -> r val -> r bod -> Doc
mlForEach i lstVar b = vcat [
  text "for" <+> RC.variable i <+> equals <+> RC.value lstVar,
  indent $ RC.body b,
  mlEnd]

mlRange
  :: (CommonRenderSym r mthd vis param bod block stmt var scope val binder typ)
  => VS (r val) -> VS (r val) -> VS (r val) -> VS (r val)
mlRange initv finalv stepv = do
  ini <- initv
  fin <- finalv
  stp <- stepv
  d <- double
  mkVal d (RC.value ini <> text ":" <> RC.value stp <> text ":" <> RC.value fin)

mlTryCatch
  :: (CommonRenderSym r mthd vis param bod block stmt var scope val binder typ)
  => r bod -> r bod -> Doc
mlTryCatch tryB catchB = vcat [
  text "try",
  indent $ RC.body tryB,
  text "catch" <+> text "e",
  indent $ RC.body catchB,
  mlEnd]

mlArrayElem
  :: VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVar)
mlArrayElem arr' i' = do
  i <- intToIndex i'
  arr <- arr'
  mkStateVar (render $ RC.value arr) (A.innerType $ pure $ valueType arr)
    (RC.value arr <> parens (RC.value i))

mlListAdd
  :: VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
  -> MS (MatlabCode MatlabStatement)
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
  :: VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
  -> VS (MatlabCode MatlabVal)
  -> MS (MatlabCode MatlabStatement)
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
  :: (InternalBinderElim r binder, ValueElim r MatlabVal)
  => [r binder] -> r MatlabVal -> Doc
mlLambda ps ex = text "@" <> parens (binderList ps) <+> RC.value ex
