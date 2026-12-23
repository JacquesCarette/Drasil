-- | The logic to render C++ code is contained in this module
module Drasil.GOOL.LanguageRenderer.CppRenderer (
  -- * C++ Code Configuration -- defines syntax of all C++ code
  cppSProg, cppHProg, cppName, cppVersion
) where

import Drasil.FileHandling.Legacy (blank, indent, indentList)

import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.InterfaceCommon (Label, NamedArgs, BodySym(..), oneLiner,
  BlockSym(..), TypeSym(..), TypeElim(..), TypeString(..), VariableSym(..),
  VisibilitySym(..), VariableElim(..), ValueSym(..), Argument(..), Literal(..),
  MathConstant(..), VariableValue(..), CommandLineArgs(..),
  NumericExpression(..), BooleanExpression(..), Comparison(..),
  ValueExpression(..), funcApp, extFuncApp, IndexTranslator(..), Reference(..),
  Array(..), List(..), ListStatement(..), Set(..), InternalList(..),
  EmptyStatement(..), MultiStatement(..), ValueStatement(..),
  AssignStatement(..), DeclStatement(..), PrintConsole(..), ReadConsole(..),
  FileHandling(..), PrintFile(..), ReadFile(..), StringStatement(..),
  FuncAppStatement(..), BinderSym(..), CommentStatement(..),
  ControlStatement(..), ScopeSym(..), ParameterSym(..), MethodSym(..), convScope,
  BinderElim(..), (&=))
import Drasil.GOOL.InterfaceGOOL (CSStateVar, OOProg, ProgramSym(..),
  FileSym(..), ModuleSym(..), ClassSym(..), OOTypeSym(..), OOVariableSym(..),
  SelfSym(..), AttachmentSym(..), StateVarSym(..), OOValueExpression(..),
  selfMethodCall, InternalValueExp(..), objMethodCall, OOFunctionSym(..), ($.),
  GetSet(..), OODeclStatement(..), OOFuncAppStatement(..), ObserverPattern(..),
  StrategyPattern(..), OOMethodSym(..), convTypeOO, attachmentTag)
import Drasil.GOOL.Renderers (renderConstDecDef)
import Drasil.Shared.RendererClassesCommon (CommonRenderSym, ImportSym(..),
  RenderBody(..), BodyElim, RenderBlock(..), BlockElim, RenderType(..),
  InternalTypeElim(..), RenderVariable(..), InternalVarElim(variableBind),
  InternalBinderElim(..), RenderValue(..), ValueElim(valuePrec, valueInt),
  InternalListFunc(..), RenderFunction(..), FunctionElim(functionType),
  InternalAssignStmt(..), InternalIOStmt(..), InternalControlStmt(..),
  RenderStatement(..), StatementElim(..), StatementTerm(..),
  RenderVisibility(..), VisibilityElim, MethodTypeSym(..), RenderParam(..),
  ParamElim(parameterName, parameterType), RenderMethod(..), MethodElim,
  BlockCommentSym(..), ScopeElim(..))
import qualified Drasil.Shared.RendererClassesCommon as RC (body, block,
  variable, value, visibility, parameter, method, InternalBinderElim(binderElim),
  RenderValue(call))
import Drasil.GOOL.RendererClassesOO (OORenderSym, RenderFile(..),
  PermElim(binding), InternalGetSet(..), OOMethodTypeSym(..),
  OORenderMethod(..), StateVarElim, ParentSpec, RenderClass(..), ClassElim,
  RenderMod(..), ModuleElim)
import qualified Drasil.GOOL.RendererClassesOO as RC (perm, stateVar, class',
  module')

import Drasil.Shared.LanguageRenderer (addExt, classDec, blockCmtStart,
  blockCmtEnd, docCmtStart, bodyStart, bodyEnd, endStatement, commentStart,
  returnLabel, elseIfLabel, tryLabel, catchLabel, throwLabel, array', constDec',
  listSep', argc, argv, constDec, mainFunc, containing, functionDox, valueList,
  parameterList, appendToBody, surroundBody, getterName, setterName)
import qualified Drasil.Shared.LanguageRenderer as R (this', this, sqrt, fabs,
  log10, log, exp, sin, cos, tan, asin, acos, atan, floor, ceil, pow, multiStmt,
  body, param, stateVar, constVar, cast, castObj, classLevel, instanceLevel,
  break, continue, private, public, blockCmt, docCmt, addComments, commentedMod,
  commentedItem, addAssign, increment, decrement, switch, assign, subAssign,
  return', comment)
import Drasil.Shared.LanguageRenderer.Constructors (mkStateVal, mkVal,
  mkStateVar, mkVar, VSOp, unOpPrec, powerPrec, unExpr, unExpr', typeUnExpr,
  binExpr, binExpr', typeBinExpr)
import qualified Drasil.Shared.LanguageRenderer.LanguagePolymorphic as G (
  multiBody, block, multiBlock, obj, negateOp, csc, sec, cot, equalOp,
  notEqualOp, greaterOp, greaterEqualOp, lessOp, lessEqualOp, plusOp, minusOp,
  multOp, divideOp, moduloOp, var, classVar, instanceVarAccess, arrayElem,
  litChar, litDouble, litInt, litString, valueOf, arg, objAccess, objMethodCall,
  funcAppMixedArgs, newObjMixedArgs, lambda, func, get, set, listAccess, getFunc,
  setFunc, objDecNew, print, closeFile, ifCond, construct, param, method,
  getMethod, setMethod, function, buildClass, implementingClass, commentedClass,
  modFromData, fileDoc, fileFromData, defaultOptSpace, local, smartAdd,
  varDecInit)
import Drasil.Shared.LanguageRenderer.LanguagePolymorphic (classVarAccessCheck)
import qualified Drasil.Shared.LanguageRenderer.CommonPseudoOO as CP (int,
  constructor, doxFunc, doxClass, doxMod, buildModule, litArray,
  call', listAccessFunc', containsInt, string, docInOutFunc, extraClass,
  intToIndex, indexToInt, global, setMethodCall, destructorError)
import qualified Drasil.GOOL.LanguageRenderer.CommonGOOL as CG (listAppend,
  innerType)
import qualified Drasil.Shared.LanguageRenderer.CLike as C (charRender, float,
  double, char, listType, void, notOp, andOp, orOp, litTrue, litFalse, litFloat,
  inlineIf, libFuncAppMixedArgs, libNewObjMixedArgs, listSize, statement,
  setType, extObjDecNew, for, while, multiAssignError, multiReturnError,
  multiTypeError)
import qualified Drasil.Shared.LanguageRenderer.Macros as M (runStrategy,
  listSlice, stringListVals, stringListLists, forRange, notifyObservers)
import Drasil.Shared.AST (Terminator(..), VisibilityTag(..), AttachmentTag(..),
  onAttachment, AttachmentData(..), ad, FileType(..), FileData(..), fileD,
  FuncData(..), fd, ModData(..), md, updateMod, ParamData(..), pd, ProgData(..),
  progD, StateVarData(..), svd, TypeData(..), td, ValData(..), vd, VarData(..),
  vard, BinderD(..), bindFormD, ScopeData)
import Drasil.Shared.Helpers (angles, doubleQuotedText, hicat, vibcat,
  emptyIfEmpty, toState, onStateValue, on2StateValues, on3StateValues,
  onStateList, on2StateLists, on2StateWrapped)
import Drasil.Shared.State (CS, MS, VS, lensGStoFS, lensCStoMS, lensCStoVS,
  lensMStoVS, lensVStoMS, modifyReturn, addLangImport, addLangImportVS,
  getLangImports, getLibImports, addModuleImportVS, getModuleImports,
  addHeaderLangImport, getHeaderLangImports, addHeaderModImport,
  getHeaderLibImports, getHeaderModImports, addDefine, getDefines,
  addHeaderDefine, getHeaderDefines, addUsing, getUsing, addHeaderUsing,
  getHeaderUsing, setFileType, getModuleName, setClassName, getClassName,
  setCurrMain, getCurrMain, getClassMap, setVisibility, getVisibility,
  setCurrMainFunc, getCurrMainFunc, useVarName, setVarScope, getVarScope)

import Prelude hiding (break,print,(<>),sin,cos,tan,floor,pi,log,exp,mod,max)
import qualified Prelude as P ((<>))
import Control.Lens.Zoom (zoom)
import Control.Monad (join)
import Control.Monad.State (modify)
import Data.Composition ((.:), (.:.), (.::))
import Data.List (sort)
import qualified Data.Map as Map (lookup)
import Text.PrettyPrint.HughesPJ (Doc, text, (<>), (<+>), ($$), hcat, braces,
  parens, empty, equals, vcat, lbrace, rbrace, colon, isEmpty, quotes, semi, render)

import qualified Drasil.Shared.LanguageRenderer.Common as CS

cppHdrExt, cppSrcExt :: String
cppHdrExt = "hpp"
cppSrcExt = "cpp"

-----------------
-- Source File --
-----------------

newtype CppSProg = CppSProg {cppSProg :: ProgData}
newtype CppSFile = CppSFile {cppSFile :: FileData}
newtype CppSMod = CppSMod {cppSMod  :: ModData}
newtype CppSClass = CppSClass {cppSClass :: Doc}
newtype CppSStateVar = CppSSV {cppSStateVar :: StateVarData}
newtype CppSMethod = CppSMthd {cppSMethod :: MethodData}
newtype CppSAttachment = CppSAttch {cppSAttachment :: AttachmentData}
newtype CppSVisibility = CppSVis {cppSVis :: (Doc, VisibilityTag)}
newtype CppSParam = CppSParam {cppSParam :: ParamData}
newtype CppSBody = CppSBody {cppSBody :: Doc}
newtype CppSBlock = CppSBlock {cppSBlock :: Doc}
newtype CppSStatement = CppSStmt {cppSStmt :: (Doc, Terminator)}
newtype CppSVar = CppSVar {cppSVar :: VarData}
newtype CppSScope = CppSScp {cppSScp :: ScopeData}
newtype CppSVal = CppSVal {cppSVal :: ValData}
newtype CppSBinder = CppSBind {cppSBind :: BinderD}
newtype CppSType = CppSType {cppSType :: TypeData}

instance OOProg CppSProg CppSFile CppSMod CppSClass CppSStateVar CppSMethod CppSAttachment CppSVisibility CppSParam CppSBody CppSBlock CppSStatement CppSVar CppSScope CppSVal CppSBinder CppSType
instance CommonRenderSym CppSMethod CppSVisibility CppSParam CppSBody CppSBlock CppSStatement CppSVar CppSScope CppSVal CppSBinder CppSType
instance OORenderSym CppSFile CppSMod CppSClass CppSStateVar CppSMethod CppSAttachment CppSVisibility CppSParam CppSBody CppSBlock CppSStatement CppSVar CppSScope CppSVal CppSBinder CppSType

instance ProgramSym CppSProg CppSFile where
  prog n st = onStateList
    (CppSProg . progD n st) .
    fmap (zoom lensGStoFS . fmap cppSFile)

instance FileSym CppSFile CppSMod where
  fileDoc m = do
    modify (setFileType Source)
    G.fileDoc cppSrcExt m

  docMod = CP.doxMod cppSrcExt

instance RenderFile CppSFile CppSMod CppSStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    cmt <- cmt'
    mn <- getCurrMain
    pure $ if mn
      then CppSFile $ R.commentedMod (cppSFile fl) cmt
      else fl

  fileFromData = G.fileFromData (\f -> CppSFile . fileD f . cppSMod)

instance ImportSym CppSStatement where
  langImport n = CppSStmt (inc <+> angles (text n), Empty)
  modImport n = CppSStmt (inc <+> doubleQuotedText (addExt cppHdrExt n), Empty)

instance AttachmentSym CppSAttachment where
  classLevel =  CppSAttch $ ad ClassLevel R.classLevel
  instanceLevel = CppSAttch $ ad InstanceLevel R.instanceLevel

instance PermElim CppSAttachment where
  perm = attachmentDoc . cppSAttachment
  binding = attachment . cppSAttachment

instance BodySym CppSBody CppSBlock where
  body = onStateList (CppSBody . R.body . fmap cppSBlock)

  addComments s = onStateValue (CppSBody . R.addComments s commentStart . cppSBody)

instance RenderBody CppSBody where
  multiBody = fmap CppSBody . G.multiBody

instance BodyElim CppSBody where
  body = cppSBody

instance BlockSym CppSBlock CppSStatement where
  block = fmap CppSBlock . G.block

instance RenderBlock CppSBlock where
  multiBlock = fmap CppSBlock . G.multiBlock

instance BlockElim CppSBlock where
  block = cppSBlock

instance TypeSym CppSType where
  bool = cppBoolType
  int = CP.int
  float = C.float
  double = C.double
  char = C.char
  string = do
    modify (addUsing cppString . addLangImportVS cppString)
    CP.string
  infile = do
    modify (addUsing cppInfile)
    cppInfileType
  outfile = do
    modify (addUsing cppOutfile)
    cppOutfileType
  referenceType = cppReferenceType
  listType t = do
    modify (addUsing vector . addLangImportVS vector)
    C.listType vector t
  setType t = do
    modify (addUsing cppSet . addLangImportVS cppSet)
    C.setType cppSet t
  arrayType = listType
  innerType = CG.innerType
  funcType = cppFuncType
  void = C.void

instance OOTypeSym CppSType where
  obj n = do
    cn <- zoom lensVStoMS getClassName
    if cn == n then G.obj n else
      getClassMap >>= (\cm -> maybe id ((>>) . modify . addModuleImportVS)
        (Map.lookup n cm) (G.obj n))

instance RenderType CppSType where
  multiType _ = error $ C.multiTypeError cppName
  typeFromData t s d = pure $ CppSType $ td t s d

instance TypeElim CppSType where
  getCodeType = cType . cppSType

instance TypeString CppSType where
  getTypeString = typeString . cppSType

instance InternalTypeElim CppSType where
  type' = typeDoc . cppSType

instance ScopeSym CppSScope where
  global = CppSScp CP.global
  mainFn = local
  local = CppSScp G.local

instance ScopeElim CppSScope where
  scopeData = id

instance VariableSym CppSVar CppSType where
  var          = G.var
  constant     = var
  extVar l n t = modify (addModuleImportVS l) >> var n t

instance OOVariableSym CppSVar CppSVal CppSType where
  classVar = G.classVar
  classConst = classVar
  classVarAccess c' v'= do
    c <- c'
    v <- v'
    vfd <- varFromData
      (variableBind v) (getTypeString c `nmSpcAccess` variableName v)
      (toState $ variableType v) (cppClassVarAccess (type' c) (RC.variable v))
    toState $ classVarAccessCheck vfd
  extClassVarAccess c v = do
    t <- c
    cm <- getClassMap
    maybe id ((>>) . modify . addModuleImportVS)
      (Map.lookup (getTypeString t) cm) $ classVarAccess (pure t) v
  instanceVarAccess ob vr = do
    ob' <- ob
    vr' <- vr
    let objTp = getCodeType $ valueType ob'
    case objTp of
      (Reference _) -> let
          instanceVarAccess' ClassLevel = error
            "Cannot access class-level variables through an object, use classVarAccess instead"
          instanceVarAccess' InstanceLevel = mkVar
            (render (RC.value ob') P.<> ptrAccess P.<> variableName vr')
            (variableType vr') (RC.value ob' <> ptrAccess' <> RC.variable vr')
        in instanceVarAccess' (variableBind vr')
      _ -> G.instanceVarAccess ob vr

instance SelfSym CppSVar where
  self = do
    l <- zoom lensVStoMS getClassName
    mkStateVar R.this (referenceType $ obj l) R.this'

instance VariableElim CppSVar CppSType where
  variableName = varName . cppSVar
  variableType = CppSType . varType . cppSVar

instance InternalVarElim CppSVar where
  variableBind = varBind . cppSVar
  variable = varDoc . cppSVar

instance RenderVariable CppSVar CppSType where
  varFromData b n t' d = do
    t <- t'
    toState $ (CppSVar .: vard b n) (cppSType t) d

instance ValueSym CppSVal CppSType where
  valueType = CppSType . valType . cppSVal

instance Argument CppSVal where
  pointerArg = id

instance Literal CppSVal CppSType where
  litTrue = C.litTrue
  litFalse = C.litFalse
  litChar = G.litChar quotes
  litDouble = G.litDouble
  litFloat = C.litFloat
  litInt = G.litInt
  litString = G.litString
  litArray = CP.litArray braces
  litSet = cppLitSet setType
  litList = CP.litArray braces

instance MathConstant CppSVal where
  pi = do
    modify (addDefine mathDefines)
    addMathHImport (mkStateVal double cppPi)

instance VariableValue CppSVar CppSVal where
  valueOf = G.valueOf

instance CommandLineArgs CppSVal where
  arg n = G.arg (litInt $ n+1) argsList
  argsList = mkStateVal argvType (text argv)
  argExists i = listSize argsList ?> litInt (fromIntegral $ i+1)

instance NumericExpression CppSVal where
  (#~) = unExpr' G.negateOp
  (#/^) = unExpr cppSqrtOp
  (#|) = unExpr cppAbsOp
  (#+) = binExpr G.plusOp
  (#-) = binExpr G.minusOp
  (#*) = binExpr G.multOp
  (#/) = binExpr G.divideOp
  (#%) = binExpr G.moduloOp
  (#^) = binExpr' $ addMathHImport cppPowerOp

  log = unExpr cppLogOp
  ln = unExpr cppLnOp
  exp = unExpr cppExpOp
  sin = unExpr cppSinOp
  cos = unExpr cppCosOp
  tan = unExpr cppTanOp
  csc = G.csc
  sec = G.sec
  cot = G.cot
  arcsin = unExpr cppAsinOp
  arccos = unExpr cppAcosOp
  arctan = unExpr cppAtanOp
  floor = unExpr cppFloorOp
  ceil = unExpr cppCeilOp

instance BooleanExpression CppSVal where
  (?!) = typeUnExpr C.notOp bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison CppSVal where
  (?<) = typeBinExpr G.lessOp bool
  (?<=) = typeBinExpr G.lessEqualOp bool
  (?>) = typeBinExpr G.greaterOp bool
  (?>=) = typeBinExpr G.greaterEqualOp bool
  (?==) = typeBinExpr G.equalOp bool
  (?!=) = typeBinExpr G.notEqualOp bool

instance ValueExpression CppSVar CppSVal CppSBinder CppSType where
  inlineIf = C.inlineIf

  funcAppMixedArgs = G.funcAppMixedArgs
  extFuncAppMixedArgs l n t vs ns = do
    modify (addModuleImportVS l)
    funcAppMixedArgs n t vs ns
  libFuncAppMixedArgs = C.libFuncAppMixedArgs

  lambda = G.lambda cppLambda

  notNull v = v

instance OOValueExpression CppSVar CppSVal CppSType where
  newObjMixedArgs = G.newObjMixedArgs ""
  extNewObjMixedArgs l t vs ns = do
    modify (addModuleImportVS l)
    newObjMixedArgs t vs ns
  libNewObjMixedArgs = C.libNewObjMixedArgs

instance RenderValue CppSVar CppSVal CppSType where
  inputFunc = addIOStreamImport $ mkStateVal string (text cin)
  printFunc = addIOStreamImport $ mkStateVal void (text cout)
  printLnFunc = addIOStreamImport $ mkStateVal void (text cout)
  printFileFunc = on2StateWrapped (\vt w -> mkVal vt (RC.value w)) void
  printFileLnFunc = on2StateWrapped (\vt w -> mkVal vt (RC.value w)) void

  cast = cppCast

  call = CP.call' cppName

  valFromData p i t' d = do
    t <- t'
    toState $ (CppSVal .: vd p i) (cppSType t) d

instance ValueElim CppSVal where
  valuePrec = valPrec . cppSVal
  valueInt = valInt . cppSVal
  value = val . cppSVal

instance InternalValueExp CppSVar CppSVal CppSType where
  objMethodCallMixedArgs' fn tp ob posArgs nmArgs = do
    ob' <- ob
    let objTp = getCodeType $ valueType ob'
    case objTp of
      (Reference _) -> RC.call Nothing (Just $ RC.value ob' <> ptrAccess') fn tp posArgs nmArgs
      _ -> G.objMethodCall fn tp ob posArgs nmArgs
  classMethodCallMixedArgs' f t cls vs ns = do
    c <- cls
    RC.call Nothing (Just $ type' c <> text nmSpc) f t vs ns

instance OOFunctionSym CppSVal CppSType where
  func = G.func
  objAccess vl f' = do
    f <- f'
    G.objAccess vl (pure f)

instance GetSet CppSVar CppSVal where
  get = G.get
  set = G.set

instance IndexTranslator CppSVal where
  intToIndex = CP.intToIndex
  indexToInt = CP.indexToInt

instance Reference CppSVal where
  makeRef vl = do
    vl' <- vl
    let vlTyp = getCodeType $ valueType vl'
        vlDoc = RC.value vl'
    mkStateVal (convTypeOO $ Reference vlTyp) (cppPtr <> vlDoc)
  maybeDeref vl = do
    vl' <- vl
    let vlTyp = getCodeType $ valueType vl'
        vlDoc = RC.value vl'
    case vlTyp of
      (Reference tp) -> mkStateVal (convTypeOO tp) (cppDeref <> vlDoc)
      _ -> vl

instance Array CppSVar CppSVal where
  arrayElem = G.arrayElem
  arrayLength = listSize
  arrayCopy = id -- C++ automatically copies std::vectors on assignment

instance List CppSVal where
  -- TODO [Brandon Bosman, 06/10/2026]: Check if the cast is really necessary
  listSize v = cast int (C.listSize "size" v)
  listAccess = G.listAccess
  listAccessFromEnd v n = listAccess v (listSize v #- G.smartAdd (litInt 1) n)
  indexOf l v = addAlgorithmImportVS $ cppsIndexFunc l v #- iterBegin l

instance ListStatement CppSStatement CppSVal where
  listAdd list idx vl = valStmt $
    objMethodCall void list cppListAdd [iterBegin list #+ idx, vl]
  listAppend = CG.listAppend cppListAppend
  listSet list idx vl = do
    listAccessVal <- zoom lensMStoVS (listAccess list idx)
    let listAccessVar =
          mkVar (render $ RC.value listAccessVal) (valueType listAccessVal) (RC.value listAccessVal)
    listAccessVar &= vl

instance Set CppSVal where
  contains = CP.containsInt cppIndex cppIterEnd
  setAdd = CP.setMethodCall cppListAdd
  setRemove = CP.setMethodCall cppListRemove
  setUnion = error "not done yet"

instance InternalList CppSBlock CppSVar CppSVal where
  listSlice' = M.listSlice

instance InternalGetSet CppSVar CppSVal CppSType where
  getFunc = G.getFunc
  setFunc = G.setFunc

instance InternalListFunc CppSVal CppSType where
  listAccessFunc = CP.listAccessFunc' cppListAccess

instance BinderSym CppSBinder CppSType where
  binder nm tp = (CppSBind . bindFormD nm) <$> fmap cppSType tp

instance BinderElim CppSBinder CppSType where
  binderName = bindName . cppSBind
  binderType = CppSType . bindType . cppSBind

instance InternalBinderElim CppSBinder where
  binderElim = text . bindName . cppSBind

instance RenderFunction CppSType where
  funcFromData d = onStateValue ((`fd` d) . cppSType)

instance FunctionElim CppSType where
  functionType = CppSType . fType

instance InternalAssignStmt CppSStatement CppSVar CppSVal where
  multiAssign _ _ = error $ C.multiAssignError cppName

instance InternalIOStmt CppSStatement CppSVal where
  printSt nl _ = cppPrint nl

instance InternalControlStmt CppSStatement CppSVal where
  multiReturn _ = error $ C.multiReturnError cppName

instance RenderStatement CppSStatement where
  loopStmt s' = do
    s <- s'
    pure $ CppSStmt (preStatement s, Empty)

instance StatementElim CppSStatement where
  statement = C.statement
  preStatement = fst . cppSStmt

instance StatementTerm CppSStatement where
  statementTerm = snd . cppSStmt

instance EmptyStatement CppSStatement where
  emptyStmt = pure $ CppSStmt (empty, Empty)
instance MultiStatement CppSStatement where
  multi = onStateList (CppSStmt . R.multiStmt . fmap cppSStmt)
instance ValueStatement CppSStatement CppSVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    pure $ CppSStmt (RC.value v, Semi)

instance AssignStatement CppSStatement CppSVar CppSVal where
  assign vr' v' = do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    pure $ CppSStmt (R.assign vr v, Semi)
  (&-=) vr' v' = do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    pure $ CppSStmt (R.subAssign vr v, Semi)
  (&+=) vr' v'= do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    pure $ CppSStmt (R.addAssign vr v, Semi)
  (&++) vr' = do
    vr <- zoom lensMStoVS vr'
    pure $ CppSStmt (R.increment vr, Semi)
  (&--) vr' = do
    vr <- zoom lensMStoVS vr'
    pure $ CppSStmt (R.decrement vr, Semi)

instance DeclStatement CppSBody CppSStatement CppSVar CppSScope CppSVal where
  -- TODO [Brandon Bosman, 05/29/2026]: consider re-enabling `varDec` for arrays
  varDec v' scp = do
    v <- zoom lensMStoVS v'
    let tp = (cType . cppSType . variableType) v
    case tp of
      (Array _) -> error "Can't use `varDec` for C++ arrays; use `arrayDec`"
      _         -> do
        G.varDecInit cppSScp v scp
        pure $ CppSStmt
          ( attachmentDoc (cppSAttachment $ attachmentTag (variableBind v)) <+>
            type' (variableType v) <+>
            RC.variable v
          , Semi)
  varDecDef vr scp vl' = do
    vDec <- varDec vr scp
    vl <- zoom lensMStoVS vl'
    pure $ CppSStmt (preStatement vDec <+> equals <+> RC.value vl, Semi)
  setDec = varDec
  setDecDef = varDecDef
  listDec n vr scp = do
    let szDoc = parens (text $ show n)
    vDec <- varDec vr scp
    pure $ CppSStmt (preStatement vDec <> szDoc, Semi)
  listDecDef = cppsListDecDef cppsListDecDefDoc
  arrayDec n _ vr scp = do
    decBase <- arrayDecBase vr scp
    let sz' = litInt n :: VS (CppSVal)
    sz <- zoom lensMStoVS sz'
    pure $ CppSStmt (decBase <> parens (RC.value sz), Semi)
  arrayDecDef vr scp vals = do
    decBase <- arrayDecBase vr scp
    vs <- mapM (zoom lensMStoVS) vals
    pure $ CppSStmt (decBase <+> braces (valueList vs), Semi)
  constDecDef vr' scp vl' = do
    vr <- zoom lensMStoVS vr'
    vl <- zoom lensMStoVS vl'
    G.varDecInit cppSScp vr scp
    pure $ CppSStmt (renderConstDecDef vr vl, Semi)
  funcDecDef = cppFuncDecDef

instance OODeclStatement CppSStatement CppSVar CppSScope CppSVal where
  objDecDef = varDecDef
  objDecNew = G.objDecNew
  extObjDecNew = C.extObjDecNew

instance PrintConsole CppSStatement CppSVal where
  print      = G.print False Nothing printFunc
  printLn    = G.print True  Nothing printLnFunc
  printStr   = G.print False Nothing printFunc   . litString
  printStrLn = G.print True  Nothing printLnFunc . litString

instance ReadConsole CppSStatement CppSVar where
  getInput v = cppInput v inputFunc
  discardInput = addAlgorithmImport $ addLimitsImport $ cppDiscardInput '\n'
    inputFunc

instance FileHandling CppSStatement CppSVar CppSVal where
  openFileR = cppOpenFile cppR
  openFileW = cppOpenFile cppW
  openFileA = cppOpenFile cppA
  closeFile = G.closeFile cppClose

instance PrintFile CppSStatement CppSVal where
  printFile f      = G.print False (Just f) (printFileFunc f)
  printFileLn f    = G.print True  (Just f) (printFileLnFunc f)
  printFileStr f   = G.print False (Just f) (printFileFunc f)   . litString
  printFileStrLn f = G.print True  (Just f) (printFileLnFunc f) . litString

instance ReadFile CppSStatement CppSVar CppSVal where
  getFileInput f v = cppInput v f
  discardFileInput f = addAlgorithmImport $ addLimitsImport $
    cppDiscardInput ' ' f
  getFileInputLine f v = valStmt $ getLineFunc f (valueOf v)
  discardFileLine f = addLimitsImport $ cppDiscardInput '\n' f
  getFileInputAll f v = do
    v' <- zoom lensMStoVS v
    scpData <- getVarScope $ variableName v'
    let scp = convScope scpData
        l_line = "nextLine"
        var_line = var l_line string
        v_line = valueOf var_line
    multi [varDec var_line scp,
      while (getLineFunc f v_line)
        (oneLiner $ listAppend (valueOf v) v_line)]

instance StringStatement CppSStatement CppSVar CppSVal where
  stringSplit d vnew s = do
    vn <- zoom lensMStoVS vnew
    scpData <- getVarScope $ variableName vn
    let scp = convScope scpData
        l_ss = "ss"
        var_ss = var l_ss (obj stringstream)
        v_ss = valueOf var_ss
        l_word = "word"
        var_word = var l_word string
        v_word = valueOf var_word
    modify (addLangImport sstream) >> multi [
        valStmt $ valueOf vnew $. clearFunc,
        varDec var_ss scp,
        valStmt $ cppsStrFunc v_ss s,
        varDec var_word scp,
        while (getLine3ArgFunc v_ss v_word d)
          (oneLiner $ listAppend (valueOf vnew) v_word)
      ]

  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement CppSStatement CppSVar CppSVal where
  inOutCall = cppInOutCall funcApp
  extInOutCall m = cppInOutCall (extFuncApp m)

instance OOFuncAppStatement CppSStatement CppSVar CppSVal where
  selfInOutCall = cppInOutCall selfMethodCall

instance CommentStatement CppSStatement where
  comment c = pure $ CppSStmt (R.comment c commentStart, Empty)

instance ControlStatement CppSBody CppSStatement CppSVar CppSVal where
  break = pure $ CppSStmt (R.break, Semi)
  continue = pure $ CppSStmt (R.continue, Semi)

  returnStmt v' = do
    v <- zoom lensMStoVS v'
    pure $  CppSStmt (R.return' [v], Semi)

  throw msg' = do
    msg <- zoom lensMStoVS (litString msg')
    pure $ CppSStmt (cppThrowDoc msg, Semi)

  ifCond cs eBody = do
    let condPair (v, b) = on2StateValues
          (\val bd -> (RC.value val, RC.body bd)) (zoom lensMStoVS v) b
    condPair' <- traverse condPair cs
    elseSec <- onStateValue (\bd -> emptyIfEmpty (RC.body bd) (RC.body bd)) eBody
    pure $ CppSStmt
      (G.ifCond parens bodyStart G.defaultOptSpace elseIfLabel bodyEnd empty condPair' elseSec,
      Empty)
  switch val' cases' dflt' = do
    brk <- break @CppSBody
    val <- zoom lensMStoVS val'
    vals <- mapM (zoom lensMStoVS . fst) cases'
    bods <- mapM snd cases'
    dflt <- dflt'
    pure $ CppSStmt (R.switch parens brk val dflt (zip vals bods), Semi)

  ifExists _ ifBody _ = do
    ifb <- ifBody
    pure $ CppSStmt (RC.body ifb, Empty) -- All variables are initialized in C++

  for initial' vGuard' update' bod' = do
    initial <- loopStmt initial'
    vGuard <- zoom lensMStoVS vGuard'
    update <- loopStmt update'
    bod <- bod'
    pure $ CppSStmt
      (C.for
       (preStatement initial)
       (RC.value vGuard)
       (preStatement update)
       (RC.body bod)
      , Empty)
  forRange = M.forRange
  forEach = cppForEach bodyStart bodyEnd (text cppFor) (text cppIn)
  while val' bod' = do
    val <- zoom lensMStoVS val'
    bod <- bod'
    pure $ CppSStmt
      (C.while parens bodyStart bodyEnd (RC.value val) (RC.body bod),
      Empty)

  tryCatch try' catch' = do
    try <- try'
    catch <- catch'
    pure $ CppSStmt (cppTryCatch try catch, Empty)

  assert condition errorMessage = do
    addCAssertImport $ do
      cond <- zoom lensMStoVS condition
      errMsg <- zoom lensMStoVS errorMessage
      pure $ CppSStmt (cppAssert cond errMsg, Empty)

instance ObserverPattern CppSStatement CppSType where
  notifyObservers = M.notifyObservers

instance StrategyPattern CppSBody CppSBlock CppSVar CppSVal where
  runStrategy = fmap CppSBlock .:: M.runStrategy

instance VisibilitySym CppSVisibility where
  private = CppSVis (R.private, Priv)
  public = CppSVis (R.public, Pub)

instance RenderVisibility CppSVisibility where
  visibilityFromData s d = CppSVis (d, s)

instance VisibilityElim CppSVisibility where
  visibility = fst . cppSVis

instance MethodTypeSym CppSType where
  mType = zoom lensMStoVS

instance OOMethodTypeSym CppSType where
  construct = G.construct

instance ParameterSym CppSParam CppSVar where
  param = G.param R.param
  pointerParam = G.param cppPointerParamDoc

instance RenderParam CppSParam CppSVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ (CppSParam .: pd) (cppSVar v) d

instance ParamElim CppSParam CppSType where
  parameterName = variableName . (CppSVar . paramVar . cppSParam)
  parameterType = variableType . (CppSVar . paramVar . cppSParam)
  parameter = paramDoc . cppSParam

instance MethodSym CppSMethod CppSVisibility CppSParam CppSBody CppSVar CppSType where
  docMain b = commentedFunc (docComment $ toState $ functionDox mainDesc
    [(argc, argcDesc), (argv, argvDesc)] [mainReturnDesc]) (mainFunction b)
  function = G.function
  mainFunction b = intFunc
    True mainFunc public classLevel (mType int) [param argcVar, param argvVar]
    (on2StateValues
      (CppSBody .: appendToBody . cppSBody)
      b
      (fmap cppSStmt $ returnStmt $ litInt 0)
    )
    where argcVar = var argc int
          argvVar = do
            t <- typeFromData (List String)
              (constDec P.<> " " P.<> C.charRender) (constDec' <+> text
              C.charRender)
            mkVar argv t (cppDeref <> text argv <> array')
  docFunc = CP.doxFunc

  inOutFunc n s = cppsInOut (function n s)
  docInOutFunc n s = CP.docInOutFunc (inOutFunc n s)

instance OOMethodSym CppSMethod CppSAttachment CppSVisibility CppSParam CppSBody CppSVar CppSVal CppSType where
  method = G.method
  getMethod = G.getMethod
  setMethod = G.setMethod
  constructor = cppConstructor

  inOutMethod n s p = cppsInOut (method n s p)
  docInOutMethod n s p = CP.docInOutFunc (inOutMethod n s p)

instance RenderMethod CppSMethod CppSStatement where
  commentedFunc s m = CppSMthd <$>
    cppCommentedFunc Source s (fmap cppSMethod m)

  mthdFromData s d = pure $ CppSMthd $ mthd s d

instance OORenderMethod CppSMethod CppSAttachment CppSVisibility CppSParam CppSBody CppSType where
  intMethod m n s _ t ps b = do
    modify (if m then setCurrMain else id)
    c <- getClassName
    cppsIntFunc (cppsMethod [] n c) s t ps b
  intFunc m n s _ t ps b = do
    modify (if m then setCurrMainFunc m . setCurrMain else id)
    cppsIntFunc (cppsFunction n) s t ps b
  destructor = error $ CP.destructorError cppName

instance MethodElim CppSMethod where
  method = mthdDoc . cppSMethod

instance StateVarSym CppSStateVar CppSAttachment CppSVisibility CppSVar CppSVal where
  stateVar s _ _ = pure $ CppSSV $ svd (snd (cppSVis s)) empty
  stateVarDef = cppsStateVarDef empty
  constVar s = cppsStateVarDef constDec' s classLevel

instance StateVarElim CppSStateVar where
  stateVar = stVar . cppSStateVar

instance ClassSym CppSClass CppSStateVar CppSMethod where
  buildClass = G.buildClass cppsInheritFunc
  extraClass = CP.extraClass cppsInheritFunc
  implementingClass = G.implementingClass cppsImplementsFunc

  docClass = CP.doxClass

instance RenderClass CppSClass CppSStateVar CppSMethod CppSVisibility CppSStatement where
  intClass n _ _ vs cs fs = do
    modify (setClassName n)
    on2StateLists cppsClass vs (zoom lensCStoMS <$> cs P.<> fs)
  commentedClass _ cs = cs

instance ClassElim CppSClass where
  class' = cppSClass

instance ModuleSym CppSMod CppSClass CppSMethod where
  buildModule n is ms cs = CP.buildModule n (do
    ds <- getDefines
    lis <- getLangImports
    libis <- getLibImports
    mis <- getModuleImports
    us <- getUsing
    mn <- getCurrMain
    pure $ vibcat [
      if mn && length ms + length cs == 1 then empty else statement $ mi n,
      vcat ((define <+>) . text <$> ds),
      vcat (statement . li <$> lis),
      vcat (statement . mi <$> (sort (is P.<> libis) P.<> mis)),
      vcat (usingNameSpace std . Just <$> us)])
    (pure empty) (pure empty) ms cs
    where mi, li :: Label -> CppSStatement
          mi = modImport
          li = langImport

instance RenderMod CppSMod where
  modFromData n = G.modFromData n (CppSMod . md n)
  updateModuleDoc f = CppSMod . updateMod f . cppSMod

instance ModuleElim CppSMod where
  module' = modDoc . cppSMod

instance BlockCommentSym CppSStatement where
  blockComment lns = CppSStmt (R.blockCmt lns blockCmtStart blockCmtEnd, Empty)
  docComment = fmap (\lns -> CppSStmt
                      (R.docCmt lns docCmtStart blockCmtEnd, Empty))

-----------------
-- Header File --
-----------------

newtype CppHProg = CppHProg {cppHProg :: ProgData}
newtype CppHFile = CppHFile {cppHFile :: FileData}
newtype CppHMod = CppHMod {cppHMod  :: ModData}
newtype CppHClass = CppHClass {cppHClass :: Doc}
newtype CppHStateVar = CppHSV {cppHStateVar :: StateVarData}
newtype CppHMethod = CppHMthd {cppHMethod :: MethodData}
newtype CppHAttachment = CppHAttch {cppHAttachment :: AttachmentData}
newtype CppHVisibility = CppHVis {cppHVis :: (Doc, VisibilityTag)}
newtype CppHParam = CppHParam {cppHParam :: ParamData}
newtype CppHBody = CppHBody {cppHBody :: Doc}
newtype CppHBlock = CppHBlock {cppHBlock :: Doc}
newtype CppHStatement = CppHStmt {cppHStmt :: (Doc, Terminator)}
newtype CppHVar = CppHVar {cppHVar :: VarData}
newtype CppHScope = CppHScp {cppHScp :: ScopeData}
newtype CppHVal = CppHVal {cppHVal :: ValData}
newtype CppHBinder = CppHBind {cppHBind :: BinderD}
newtype CppHType = CppHType {cppHType :: TypeData}

instance OOProg CppHProg CppHFile CppHMod CppHClass CppHStateVar CppHMethod CppHAttachment CppHVisibility CppHParam CppHBody CppHBlock CppHStatement CppHVar CppHScope CppHVal CppHBinder CppHType
instance CommonRenderSym CppHMethod CppHVisibility CppHParam CppHBody CppHBlock CppHStatement CppHVar CppHScope CppHVal CppHBinder CppHType
instance OORenderSym CppHFile CppHMod CppHClass CppHStateVar CppHMethod CppHAttachment CppHVisibility CppHParam CppHBody CppHBlock CppHStatement CppHVar CppHScope CppHVal CppHBinder CppHType

instance ProgramSym CppHProg CppHFile where
  prog n st = onStateList
    (CppHProg . progD n st) .
    fmap (zoom lensGStoFS . fmap cppHFile)

instance FileSym CppHFile CppHMod where
  fileDoc mdl = do
    modify (setFileType Header)
    m <- mdl
    nm <- getModuleName
    let fp = addExt cppHdrExt nm
        updm = updateModuleDoc
                 (\d -> emptyIfEmpty d
                   (vibcat
                     [ RC.block $ (CppHBlock . cpphtop) m
                     , d
                     , endif
                     ]
                   )
                 )
                 m
    fileFromData fp (toState updm)

  docMod = CP.doxMod cppHdrExt

instance RenderFile CppHFile CppHMod CppHStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    cmt <- cmt'
    let m = fl
    pure $ if isEmpty (RC.module' (CppHMod $ fileMod (cppHFile m) :: CppHMod))
      then m
      else CppHFile $ R.commentedMod (cppHFile m) cmt

  fileFromData = G.fileFromData (\f -> CppHFile . fileD f . cppHMod)

instance ImportSym CppHStatement where
  langImport n = CppHStmt (inc <+> angles (text n), Empty)
  modImport n = CppHStmt (inc <+> doubleQuotedText (addExt cppHdrExt n), Empty)

instance AttachmentSym CppHAttachment where
  classLevel = CppHAttch $ ad ClassLevel R.classLevel
  instanceLevel = CppHAttch $ ad InstanceLevel R.instanceLevel

instance PermElim CppHAttachment where
  perm = attachmentDoc . cppHAttachment
  binding = attachment . cppHAttachment

instance BodySym CppHBody CppHBlock where
  body _ = pure $ CppHBody empty

  addComments _ _ = pure $ CppHBody empty

instance RenderBody CppHBody where
  multiBody = fmap CppHBody . G.multiBody

instance BodyElim CppHBody where
  body = cppHBody 

instance BlockSym CppHBlock CppHStatement where
  block _ = pure $ CppHBlock empty

instance RenderBlock CppHBlock where
  multiBlock = fmap CppHBlock . G.multiBlock

instance BlockElim CppHBlock where
  block = cppHBlock

instance TypeSym CppHType where
  bool = cppBoolType
  int = CP.int
  float = C.float
  double = C.double
  char = C.char
  string = do
    modify (addHeaderUsing cppString . addHeaderLangImport cppString)
    CP.string
  infile = do
    modify (addHeaderUsing cppInfile)
    cppInfileType
  outfile = do
    modify (addHeaderUsing cppOutfile)
    cppOutfileType
  referenceType = cppReferenceType
  listType t = do
    modify (addHeaderUsing vector . addHeaderLangImport vector)
    C.listType vector t
  setType t = do
    modify (addHeaderUsing cppSet . addHeaderLangImport cppSet)
    C.setType cppSet t
  arrayType = listType
  innerType = CG.innerType
  funcType = CS.funcType
  void = C.void

instance OOTypeSym CppHType where
  obj n = getClassMap >>= (\cm -> maybe id ((>>) . modify . addHeaderModImport)
    (Map.lookup n cm) $ G.obj n)

instance TypeElim CppHType where
  getCodeType = cType . cppHType

instance TypeString CppHType where
  getTypeString = typeString . cppHType

instance RenderType CppHType where
  multiType _ = error $ C.multiTypeError cppName
  typeFromData t s d = pure $ CppHType $ td t s d

instance InternalTypeElim CppHType where
  type' = typeDoc . cppHType

instance ScopeSym CppHScope where
  global = CppHScp CP.global
  mainFn = local
  local = CppHScp G.local

instance ScopeElim CppHScope where
  scopeData = id

instance VariableSym CppHVar CppHType where
  var           = G.var
  constant  _ _ = mkStateVar "" void empty
  extVar  _ _ _ = mkStateVar "" void empty

instance OOVariableSym CppHVar CppHVal CppHType where
  classVar = G.classVar
  classConst = classVar
  classVarAccess _ _ = mkStateVar "" void empty
  extClassVarAccess _ _ = mkStateVar "" void empty
  instanceVarAccess = G.instanceVarAccess

instance SelfSym CppHVar where
  self = mkStateVar "" void empty

instance VariableElim CppHVar CppHType where
  variableName = varName . cppHVar
  variableType = CppHType . varType . cppHVar

instance InternalVarElim CppHVar where
  variableBind = varBind . cppHVar
  variable = varDoc . cppHVar

instance RenderVariable CppHVar CppHType where
  varFromData b n t' d = do
    t <- t'
    toState $ (CppHVar .: vard b n) (cppHType t) d

instance ValueSym CppHVal CppHType where
  valueType = CppHType . valType . cppHVal

instance Argument CppHVal where
  pointerArg = id

instance Literal CppHVal CppHType where
  litTrue = C.litTrue
  litFalse = C.litFalse
  litChar = G.litChar quotes
  litDouble = G.litDouble
  litFloat = C.litFloat
  litInt = G.litInt
  litString = G.litString
  litArray = litList
  litSet = cppLitSet setType
  litList = CP.litArray braces

instance MathConstant CppHVal where
  pi = do
    modify (addHeaderDefine mathDefines . addHeaderLangImport mathh)
    mkStateVal double cppPi

instance VariableValue CppHVar CppHVal where
  valueOf = G.valueOf

instance CommandLineArgs CppHVal where
  arg n = G.arg (litInt $ n+1) argsList
  argsList = mkStateVal argvType (text argv)
  argExists _ = mkStateVal void empty

instance NumericExpression CppHVal where
  (#~) _ = mkStateVal void empty
  (#/^) _ = mkStateVal void empty
  (#|) _ = mkStateVal void empty
  (#+) _ _ = mkStateVal void empty
  (#-) _ _ = mkStateVal void empty
  (#*) _ _ = mkStateVal void empty
  (#/) _ _ = mkStateVal void empty
  (#%) _ _ = mkStateVal void empty
  (#^) _ _ = mkStateVal void empty

  log _ = mkStateVal void empty
  ln _ = mkStateVal void empty
  exp _ = mkStateVal void empty
  sin _ = mkStateVal void empty
  cos _ = mkStateVal void empty
  tan _ = mkStateVal void empty
  csc _ = mkStateVal void empty
  sec _ = mkStateVal void empty
  cot _ = mkStateVal void empty
  arcsin _ = mkStateVal void empty
  arccos _ = mkStateVal void empty
  arctan _ = mkStateVal void empty
  floor _ = mkStateVal void empty
  ceil _ = mkStateVal void empty

instance BooleanExpression CppHVal where
  (?!) _ = mkStateVal void empty
  (?&&) _ _ = mkStateVal void empty
  (?||) _ _ = mkStateVal void empty

instance Comparison CppHVal where
  (?<) _ _ = mkStateVal void empty
  (?<=) _ _ = mkStateVal void empty
  (?>) _ _ = mkStateVal void empty
  (?>=) _ _ = mkStateVal void empty
  (?==) _ _ = mkStateVal void empty
  (?!=) _ _ = mkStateVal void empty

instance ValueExpression CppHVar CppHVal CppHBinder CppHType where
  inlineIf _ _ _ = mkStateVal void empty

  funcAppMixedArgs _ _ _ _ = mkStateVal void empty
  extFuncAppMixedArgs _ _ _ _ _ = mkStateVal void empty
  libFuncAppMixedArgs _ _ _ _ _ = mkStateVal void empty

  lambda _ _ = mkStateVal void empty

  notNull _ = mkStateVal void empty

instance OOValueExpression CppHVar CppHVal CppHType where
  newObjMixedArgs _ _ _ = mkStateVal void empty
  extNewObjMixedArgs _ _ _ _ = mkStateVal void empty
  libNewObjMixedArgs _ _ _ _ = mkStateVal void empty

instance RenderValue CppHVar CppHVal CppHType where
  inputFunc = mkStateVal void empty
  printFunc = mkStateVal void empty
  printLnFunc = mkStateVal void empty
  printFileFunc _ = mkStateVal void empty
  printFileLnFunc _ = mkStateVal void empty

  cast _ _ = mkStateVal void empty

  call _ _ _ _ _ _ = mkStateVal void empty

  valFromData p i t' d = do
    t <- t'
    toState $ (CppHVal .: vd p i) (cppHType t) d

instance ValueElim CppHVal where
  valuePrec = valPrec . cppHVal
  valueInt = valInt . cppHVal
  value = val . cppHVal

instance InternalValueExp CppHVar CppHVal CppHType where
  objMethodCallMixedArgs' _ _ _ _ _ = mkStateVal void empty
  classMethodCallMixedArgs' _ _ _ _ _ = mkStateVal void empty

instance OOFunctionSym CppHVal CppHType where
  func _ _ _ = funcFromData empty (void @CppHType)
  objAccess _ _ = mkStateVal void empty

instance GetSet CppHVar CppHVal where
  get _ _ = mkStateVal void empty
  set _ _ _ = mkStateVal void empty

instance IndexTranslator CppHVal where
  intToIndex _ = mkStateVal void empty
  indexToInt _ = mkStateVal void empty

instance Reference CppHVal where
  makeRef = id
  maybeDeref = id

instance Array CppHVar CppHVal where
  arrayElem _ _ = mkStateVar "" void empty
  arrayLength = listSize
  arrayCopy = id -- C++ automatically copies std::vectors on assignment

instance List CppHVal where
  listSize _ = mkStateVal void empty
  listAccess _ _ = mkStateVal void empty
  listAccessFromEnd _ _ = mkStateVal void empty
  indexOf _ _ = mkStateVal void empty

instance ListStatement CppHStatement CppHVal where
  listAdd _ _ _ = pure $ CppHStmt (empty, Semi)
  listAppend _ _ = pure $ CppHStmt (empty, Semi)
  listSet _ _ _ = pure $ CppHStmt (empty, Empty)

instance Set CppHVal where
  contains _ _ = mkStateVal void empty
  setAdd _ _ = mkStateVal void empty
  setRemove _ _ = mkStateVal void empty
  setUnion _ _ = mkStateVal void empty

instance InternalList CppHBlock CppHVar CppHVal where
  listSlice' _ _ _ _ _ = pure $ CppHBlock empty

instance InternalGetSet CppHVar CppHVal CppHType where
  getFunc _ = funcFromData empty (void @CppHType)
  setFunc _ _ _ = funcFromData empty (void @CppHType)

instance InternalListFunc CppHVal CppHType where
  listAccessFunc _ _ = funcFromData empty (void @CppHType)

instance BinderSym CppHBinder CppHType where
  binder nm tp = (CppHBind . bindFormD nm) <$> fmap (cppHType) tp

instance BinderElim CppHBinder CppHType where
  binderName = bindName . cppHBind
  binderType = CppHType . bindType . cppHBind

instance InternalBinderElim CppHBinder where
  binderElim = text . bindName . cppHBind

instance RenderFunction CppHType where
  funcFromData d = fmap ((`fd` d) . cppHType)

instance FunctionElim CppHType where
  functionType = CppHType . fType

instance InternalAssignStmt CppHStatement CppHVar CppHVal where
  multiAssign _ _ = emptyStmt

instance InternalIOStmt CppHStatement CppHVal where
  printSt _ _ _ _ = emptyStmt

instance InternalControlStmt CppHStatement CppHVal where
  multiReturn _ = emptyStmt

instance RenderStatement CppHStatement where
  loopStmt _ = emptyStmt

instance StatementElim CppHStatement where
  statement = C.statement
  preStatement = fst . cppHStmt

instance StatementTerm CppHStatement where
  statementTerm = snd . cppHStmt

instance EmptyStatement CppHStatement where
  emptyStmt = pure $ CppHStmt (empty, Empty)

instance MultiStatement CppHStatement where
  multi _ = emptyStmt

instance ValueStatement CppHStatement CppHVal where
  valStmt _ = emptyStmt

instance AssignStatement CppHStatement CppHVar CppHVal where
  assign _ _ = emptyStmt
  (&-=) _ _ = emptyStmt
  (&+=) _ _ = emptyStmt
  (&++) _ = emptyStmt
  (&--) _ = emptyStmt

instance DeclStatement CppHBody CppHStatement CppHVar CppHScope CppHVal where
  varDec v' scp = do
    v <- zoom lensMStoVS v'
    let tp = (cType . cppHType . variableType) v
    case tp of
      (Array _) -> error "Can't use `varDec` for C++ arrays; use `arrayDec`"
      _         -> do
        G.varDecInit cppHScp v scp
        pure $ CppHStmt
          ( attachmentDoc
              (cppHAttachment $ attachmentTag (variableBind v)) <+>
            type' (variableType v) <+>
            RC.variable v
          , Semi)
  varDecDef vr scp vl' = do
    vDec <- varDec vr scp
    vl <- zoom lensMStoVS vl'
    pure $ CppHStmt (preStatement vDec <+> equals <+> RC.value vl, Semi)
  setDec = varDec
  setDecDef = varDecDef
  listDec _ _ _ = emptyStmt
  listDecDef _ _ _ = emptyStmt
  arrayDec _ _ _ _ = emptyStmt
  arrayDecDef _ _ _ = emptyStmt
  constDecDef vr' scp vl' = do
    vr <- zoom lensMStoVS vr'
    vl <- zoom lensMStoVS vl'
    G.varDecInit cppHScp vr scp
    pure $ CppHStmt (renderConstDecDef vr vl, Semi)
  funcDecDef _ _ _ _ = emptyStmt

instance OODeclStatement CppHStatement CppHVar CppHScope CppHVal where
  objDecDef _ _ _ = emptyStmt
  objDecNew _ _ _ = emptyStmt
  extObjDecNew _ _ _ _ = emptyStmt

instance PrintConsole CppHStatement CppHVal where
  print _ = emptyStmt
  printLn _ = emptyStmt
  printStr _ = emptyStmt
  printStrLn _ = emptyStmt

instance ReadConsole CppHStatement CppHVar where
  getInput _ = emptyStmt
  discardInput = emptyStmt

instance FileHandling CppHStatement CppHVar CppHVal where
  openFileR _ _ = emptyStmt
  openFileW _ _ = emptyStmt
  openFileA _ _ = emptyStmt
  closeFile _ = emptyStmt

instance PrintFile CppHStatement CppHVal where
  printFile _ _ = emptyStmt
  printFileLn _ _ = emptyStmt
  printFileStr _ _ = emptyStmt
  printFileStrLn _ _ = emptyStmt

instance ReadFile CppHStatement CppHVar CppHVal where
  getFileInput _ _ = emptyStmt
  discardFileInput _ = emptyStmt
  getFileInputLine _ _ = emptyStmt
  discardFileLine _ = emptyStmt
  getFileInputAll _ _ = emptyStmt

instance StringStatement CppHStatement CppHVar CppHVal where
  stringSplit _ _ _ = emptyStmt

  stringListVals _ _ = emptyStmt
  stringListLists _ _ = emptyStmt

instance FuncAppStatement CppHStatement CppHVar CppHVal where
  inOutCall _ _ _ _ = emptyStmt
  extInOutCall _ _ _ _ _ = emptyStmt

instance OOFuncAppStatement CppHStatement CppHVar CppHVal where
  selfInOutCall _ _ _ _ = emptyStmt

instance CommentStatement CppHStatement where
  comment _ = emptyStmt

instance ControlStatement CppHBody CppHStatement CppHVar CppHVal where
  break = emptyStmt
  continue = emptyStmt

  returnStmt _ = emptyStmt

  throw _ = emptyStmt

  ifCond _ _ = emptyStmt
  switch _ _ _ = emptyStmt

  ifExists _ _ _ = emptyStmt

  for _ _ _ _ = emptyStmt
  forRange _ _ _ _ _ = emptyStmt
  forEach _ _ _ = emptyStmt
  while _ _ = emptyStmt

  tryCatch _ _ = emptyStmt

  assert _ _ = emptyStmt

instance ObserverPattern CppHStatement CppHType where
  notifyObservers _ _ = emptyStmt

instance StrategyPattern CppHBody CppHBlock CppHVar CppHVal where
  runStrategy _ _ _ _ = pure $ CppHBlock empty

instance VisibilitySym CppHVisibility where
  private = CppHVis (R.private, Priv)
  public = CppHVis (R.public, Pub)

instance RenderVisibility CppHVisibility where
  visibilityFromData s d = CppHVis (d, s)

instance VisibilityElim CppHVisibility where
  visibility = fst . cppHVis

instance MethodTypeSym CppHType where
  mType = zoom lensMStoVS

instance OOMethodTypeSym CppHType where
  construct = G.construct

instance ParameterSym CppHParam CppHVar where
  param = G.param R.param
  pointerParam = G.param cppPointerParamDoc

instance RenderParam CppHParam CppHVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ (CppHParam .: pd) (cppHVar v) d

instance ParamElim CppHParam CppHType where
  parameterName = variableName . (CppHVar . paramVar . cppHParam)
  parameterType = variableType . (CppHVar . paramVar . cppHParam)
  parameter = paramDoc . cppHParam 

instance MethodSym CppHMethod CppHVisibility CppHParam CppHBody CppHVar CppHType where
  docMain = mainFunction
  function = G.function
  mainFunction _ = modifyReturn (setVisibility Pub) $ CppHMthd $ mthd Pub empty
  docFunc = CP.doxFunc

  inOutFunc n s = cpphInOut (function n s)
  docInOutFunc n s = CP.docInOutFunc (inOutFunc n s)

instance OOMethodSym CppHMethod CppHAttachment CppHVisibility CppHParam CppHBody CppHVar CppHVal CppHType where
  method = G.method
  getMethod v = zoom lensMStoVS v >>=
    (\v' -> method
      (getterName $ variableName v')
      public instanceLevel (toState $ variableType v')
      [] (pure $ CppHBody empty)
    )
  setMethod v = zoom lensMStoVS v >>=
    (\v' -> method
      (setterName $ variableName v')
      public instanceLevel void
      [param v] (pure $ CppHBody empty)
    )
  constructor ps is b = getClassName >>= (\n -> CP.constructor n ps is b)

  inOutMethod n s p = cpphInOut (method n s p)
  docInOutMethod n s p = CP.docInOutFunc (inOutMethod n s p)

instance RenderMethod CppHMethod CppHStatement where
  commentedFunc cmt =
    fmap CppHMthd .
    cppCommentedFunc Header cmt .
    fmap cppHMethod

  mthdFromData s d = pure $ CppHMthd $ mthd s d

instance OORenderMethod CppHMethod CppHAttachment CppHVisibility CppHParam CppHBody CppHType where
  intMethod _ n s a t ps _ = do
    modify (setVisibility (snd $ cppHVis s))
    tp <- t
    pms <- sequence ps
    pure $ CppHMthd $ mthd (snd $ cppHVis s) $ cpphMethod n tp a pms
  intFunc _ = cpphIntFunc
  destructor = error $ CP.destructorError cppName

instance MethodElim CppHMethod where
  method = mthdDoc . cppHMethod

instance StateVarSym CppHStateVar CppHAttachment CppHVisibility CppHVar CppHVal where
  stateVar s p v = do
    dec <- zoom lensCStoMS $ varDec v local
    pure $ (CppHSV .: svd) (snd (cppHVis s))
      (R.stateVar empty (RC.perm p) (statement dec))
  stateVarDef s p vr vl = do
    d <- cpphStateVarDef empty p vr vl
    pure $ CppHSV $ svd (snd (cppHVis s)) d
  constVar s vr _ = do
    vr' <- zoom lensCStoVS vr
    let attch = R.constVar empty endStatement
          (attachmentDoc (cppHAttachment classLevel))
          (cppHVar vr')
    pure $ CppHSV $ svd (snd $ cppHVis s) attch
  -- constVar s vr _ = on2StateValues (on3CodeValues svd (onCodeValue snd s) .
  --   on2CodeValues (R.constVar empty endStatement) (attachmentDoc <$> classLevel))
  --   (zoom lensCStoVS vr) (zoom lensCStoMS emptyStmt)

instance StateVarElim CppHStateVar where
  stateVar = stVar . cppHStateVar

instance ClassSym CppHClass CppHStateVar CppHMethod where
  buildClass = G.buildClass cpphInheritFunc
  extraClass = CP.extraClass cpphInheritFunc
  implementingClass = G.implementingClass cpphImplementsFunc

  docClass = CP.doxClass

instance RenderClass CppHClass CppHStateVar CppHMethod CppHVisibility CppHStatement where
  intClass n _ i vs cstrs mths = do
    modify (setClassName n)
    vars <- sequence vs
    funcs <- sequence fs
    pure $ cpphClass n i vars funcs public private
    where fs = zoom lensCStoMS <$> cstrs P.<> mths
  commentedClass = fmap CppHClass .: G.commentedClass

instance ClassElim CppHClass where
  class' = cppHClass

instance ModuleSym CppHMod CppHClass CppHMethod where
  buildModule n is = CP.buildModule n (do
    ds <- getHeaderDefines
    lis <- getHeaderLangImports
    libis <- getHeaderLibImports
    mis <- getHeaderModImports
    us <- getHeaderUsing
    pure $ vibcat [
      vcat ((define <+>) . text <$> ds),
      vcat (statement . li <$> lis),
      vcat (statement . mi <$> (sort (is P.<> libis) P.<> mis)),
      vcat (usingNameSpace std . Just <$> us)])
    (pure empty) (pure empty)
    where mi, li :: Label -> CppHStatement
          mi = modImport
          li = langImport

instance RenderMod CppHMod where
  modFromData n = G.modFromData n (CppHMod . md n)
  updateModuleDoc f = CppHMod . updateMod f . cppHMod

instance ModuleElim CppHMod where
  module' = modDoc . cppHMod

instance BlockCommentSym CppHStatement where
  blockComment lns = CppHStmt (R.blockCmt lns blockCmtStart blockCmtEnd, Empty)
  docComment = fmap (\lns -> CppHStmt
                      (R.docCmt lns docCmtStart blockCmtEnd, Empty))

-- helpers

isDtor :: Label -> Bool
isDtor ('~':_) = True
isDtor _ = False

getParam
  :: (ParameterSym param var, TypeElim typ, VariableElim var typ)
  => VS var -> MS param
getParam v = zoom lensMStoVS v >>= (\v' -> getParamFunc ((getCodeType .
  variableType) v') v)
  where getParamFunc (List _) = pointerParam
        getParamFunc (Object _) = pointerParam
        getParamFunc _ = param

data MethodData = MthD {getMthdScp :: VisibilityTag, mthdDoc :: Doc}

mthd :: VisibilityTag -> Doc -> MethodData
mthd = MthD

addAlgorithmImport :: MS a -> MS a
addAlgorithmImport v = do
  modify (addLangImport algorithm)
  v

addAlgorithmImportVS :: VS a -> VS a
addAlgorithmImportVS v = do
  modify (addLangImportVS algorithm)
  v

addFStreamImport :: a -> VS a
addFStreamImport = modifyReturn (addLangImportVS fstream)

addIOStreamImport :: VS a -> VS a
addIOStreamImport v = do
  modify (addLangImportVS iostream)
  v

addMathHImport :: VS a -> VS a
addMathHImport v = do
  modify (addLangImportVS mathh)
  v

addLimitsImport :: MS a -> MS a
addLimitsImport v = do
  modify (addLangImport limits)
  v

addCAssertImport :: MS a -> MS a
addCAssertImport v = do
  modify (addLangImport cassert)
  v

iterator :: VS CppSType -> VS CppSType
iterator t = do
    modify (addLangImportVS cppIterator)
    cppIterType $ listType t

iterBegin :: VS CppSVal -> VS CppSVal
iterBegin v = v $. cppIterBeginFunc (innerType $ onStateValue valueType v)

iterEnd :: VS CppSVal -> VS CppSVal
iterEnd v = v $. cppIterEndFunc (innerType $ onStateValue valueType v)

arrayDecBase :: VS CppSVar -> CppSScope -> MS Doc
arrayDecBase vr scp = do
  vr' <- zoom lensMStoVS vr
  modify $ useVarName $ variableName vr'
  modify $ setVarScope (variableName vr') (cppSScp $ scopeData scp)
  pure $ type' (variableType vr') <+> RC.variable vr'

cppReferenceType
  ::
    ( TypeElim typ
    , TypeString typ
    , RenderType typ
    , InternalTypeElim typ
    )
  => VS typ -> VS typ
cppReferenceType t = do
    t' <- t
    typeFromData
      (Reference (getCodeType t'))
      (getTypeString t' P.<> cppDeref')
      (type' t' <> cppDeref)

-- convenience
cppName, cppVersion :: String
cppName = "C++"
cppVersion = "gcc 10.1"

guard, inc, ifndef, define, defineSuffix, endif, using, namespace, cppPtr,
  cppDeref, streamL, streamR, cppLambdaDec, catchAll, cppPi,
  ptrAccess' :: Doc
guard = text "#"
inc = guard <> text "include"
ifndef = guard <> text "ifndef"
define = guard <> text "define"
defineSuffix = text "_h"
endif = guard <> text "endif"
using = text "using"
namespace = text "namespace"
cppPtr = text "&"
cppDeref = text cppDeref'
streamL = text "<<"
streamR = text ">>"
cppLambdaDec = text "[]"
catchAll = text "..."
cppPi = text "M_PI"
ptrAccess' = text ptrAccess

nmSpc, ptrAccess, cppFor, std, algorithm, cppString, vector, sstream, stringstream,
  fstream, iostream, limits, mathh, cassert, cppBool, cppInfile, cppOutfile,
  cppIterator, cppOpen, stod, stof, cppIgnore, numLimits, streamsize, max,
  endl, cin, cout, cppIndex, cppListAccess, cppListAdd, cppListRemove, cppListAppend,
  cppIterBegin, cppIterEnd, cppR, cppW, cppA, cppGetLine, cppClose, cppClear,
  cppStr, mathDefines, cppSet, cppIn, cppConst, cppDeref' :: String
nmSpc = "::"
ptrAccess = "->"
cppFor = "for"
std = "std"
algorithm = "algorithm"
cppString = "string"
vector = "vector"
fstream = "fstream"
iostream = "iostream"
sstream = "sstream"
stringstream = stdAccess "stringstream"
limits = "limits"
mathh = "math.h"
cassert = "cassert"
cppBool = "bool"
cppInfile = "ifstream"
cppOutfile = "ofstream"
cppIterator = "iterator"
cppOpen = "open"
stod = stdAccess "stod"
stof = stdAccess "stof"
cppIgnore = "ignore"
numLimits = stdAccess "numeric_limits"
streamsize = stdAccess "streamsize"
max = "max"
endl = stdAccess "endl"
cin = stdAccess "cin"
cout = stdAccess "cout"
cppIndex= "find"
cppListAccess = "at"
cppListAdd = "insert"
cppListRemove = "erase"
cppListAppend = "push_back"
cppIterBegin = "begin"
cppIterEnd = "end"
cppR = stdAccess (fstream `nmSpcAccess` "in")
cppW = stdAccess (fstream `nmSpcAccess` "out")
cppA = stdAccess (fstream `nmSpcAccess` "app")
cppGetLine = stdAccess "getline"
cppClose = "close"
cppClear = "clear"
cppStr = "str"
mathDefines = "_USE_MATH_DEFINES"
cppSet = "set"
cppIn = ":"
cppConst = "const"
cppDeref' = "*"

nmSpcAccess :: String -> String -> String
nmSpcAccess ns e = ns P.<> nmSpc P.<> e

nmSpcAccess' :: Doc -> Doc -> Doc
nmSpcAccess' ns e = ns <> text nmSpc <> e

stdAccess :: String -> String
stdAccess = nmSpcAccess std

stdAccess' :: Doc -> Doc
stdAccess' = nmSpcAccess' (text std)

mainDesc, argcDesc, argvDesc, mainReturnDesc :: String
mainDesc = "Controls the flow of the program"
argcDesc = "Number of command-line arguments"
argvDesc = "List of command-line arguments"
mainReturnDesc = "exit code"

cppSqrtOp :: VSOp
cppSqrtOp = cppUnaryMath R.sqrt

cppAbsOp :: VSOp
cppAbsOp = cppUnaryMath R.fabs

cppLogOp :: VSOp
cppLogOp = cppUnaryMath R.log10

cppLnOp :: VSOp
cppLnOp = cppUnaryMath R.log

cppExpOp :: VSOp
cppExpOp = cppUnaryMath R.exp

cppSinOp :: VSOp
cppSinOp = cppUnaryMath R.sin

cppCosOp :: VSOp
cppCosOp = cppUnaryMath R.cos

cppTanOp :: VSOp
cppTanOp = cppUnaryMath R.tan

cppAsinOp :: VSOp
cppAsinOp = cppUnaryMath R.asin

cppAcosOp :: VSOp
cppAcosOp = cppUnaryMath R.acos

cppAtanOp :: VSOp
cppAtanOp = cppUnaryMath R.atan

cppFloorOp :: VSOp
cppFloorOp = cppUnaryMath R.floor

cppCeilOp :: VSOp
cppCeilOp = cppUnaryMath R.ceil

cppUnaryMath :: String -> VSOp
cppUnaryMath = addMathHImport . unOpPrec

cppPowerOp :: VSOp
cppPowerOp = powerPrec R.pow

getLineFunc
  :: VS CppSVal
  -> VS CppSVal
  -> VS CppSVal
getLineFunc f v = funcApp cppGetLine string [f, v]

getLine3ArgFunc
  :: VS CppSVal
  -> VS CppSVal
  -> Char
  -> VS CppSVal
getLine3ArgFunc s v d = funcApp cppGetLine string [s, v, litChar d]

clearFunc :: VS FuncData
clearFunc = (func @CppSVal) cppClear void []

cppsStrFunc
  :: VS CppSVal
  -> VS CppSVal
  -> VS CppSVal
cppsStrFunc v s = objMethodCall string v cppStr [s]

cppsIndexFunc
  :: VS CppSVal
  -> VS CppSVal
  -> VS CppSVal
cppsIndexFunc l v = funcApp cppIndex int [iterBegin l, iterEnd l, v]

cppIterBeginFunc :: VS CppSType -> VS FuncData
cppIterBeginFunc t = func cppIterBegin (iterator t) []

cppIterEndFunc :: VS CppSType -> VS FuncData
cppIterEndFunc t = func cppIterEnd (iterator t) []

cppsListDecDef
  :: (DeclStatement bod CppSStatement var scope val)
  => ([CppSVal] -> Doc)
  -> VS var
  -> scope
  -> [VS CppSVal]
  -> MS CppSStatement
cppsListDecDef f v scp vls = do
  vdc <- varDec v scp
  vs <- zoom lensMStoVS $ sequence vls
  pure $ CppSStmt (preStatement vdc <> f vs, Semi)

cpphtop :: CppHMod -> Doc
cpphtop m = vcat [
  ifndef <+> text n <> defineSuffix,
  define <+> text n <> defineSuffix]
  where n = name $ cppHMod m

usingNameSpace :: Label -> Maybe Label -> Doc
usingNameSpace n (Just m) = using <+> text n <> colon <> colon <>
  text m <> endStatement
usingNameSpace n Nothing = using <+> namespace <+> text n <> endStatement

cppInherit :: Maybe Label -> Doc -> Doc
cppInherit n pub = maybe empty ((colon <+> pub <+>) . text) n

cppBoolType :: (RenderType typ) => VS typ
cppBoolType = typeFromData Boolean cppBool (text cppBool)

cppInfileType :: (RenderType typ) => VS typ
cppInfileType = do
  t <- typeFromData InFile cppInfile (text cppInfile)
  addFStreamImport t

argvType :: (RenderType typ) => VS typ
argvType = typeFromData (Array String) "const char**" (text "const char**")

cppOutfileType :: (RenderType typ) => VS typ
cppOutfileType = do
  t <- typeFromData OutFile cppOutfile (text cppOutfile)
  addFStreamImport t

cppIterType :: VS CppSType -> VS CppSType
cppIterType t' = do
  t <- t'
  typeFromData (getCodeType t)
    (getTypeString t `nmSpcAccess` cppIterator) (stdAccess' (type' t)
    `nmSpcAccess'` text cppIterator)

cppClassVarAccess :: Doc -> Doc -> Doc
cppClassVarAccess c v = c `nmSpcAccess'` v

cppFuncType
  :: (RenderType typ, TypeElim typ)
  => [VS typ] -> VS typ -> VS typ
cppFuncType ps' r' =  do
  ps <- sequence ps'
  r <- r'
  typeFromData (Func (getCodeType <$> ps) (getCodeType r)) "auto" (text "auto")

cppLambda :: [CppSBinder] -> CppSVal -> Doc
cppLambda ps ex = cppLambdaDec <+> parens (hicat listSep' $ zipWith (<+>)
  (type' . binderType <$> ps) (RC.binderElim <$> ps)) <+>
  bodyStart <> returnLabel <+> RC.value ex <> endStatement <> bodyEnd

stodFunc :: VS CppSVal -> VS CppSVal
stodFunc v = funcApp stod double [v]

stofFunc :: VS CppSVal -> VS CppSVal
stofFunc v = funcApp stof float [v]

ignoreFunc :: Char -> VS CppSVal -> VS CppSVal
ignoreFunc sep inFn = objMethodCall void inFn cppIgnore [maxFunc, litChar sep]

maxFunc :: VS CppSVal
maxFunc = funcApp ((numLimits `containing` streamsize) `nmSpcAccess` max) int []

cppCast
  :: VS CppSType
  -> VS CppSVal
  -> VS CppSVal
cppCast = join .: on2StateValues (\t v -> cppCast' (getCodeType t) (getCodeType $
  valueType v) t v)
  where cppCast' Double String _ v = stodFunc (toState v)
        cppCast' Float String _ v = stofFunc (toState v)
        cppCast' _ _ t v = mkStateVal (toState t) (R.castObj
          (R.cast (type' t)) (RC.value v))

cppsListDecDefDoc :: [CppSVal] -> Doc
cppsListDecDefDoc vs = braces (valueList vs)

cppFuncDecDef
  :: VS CppSVar
  -> CppSScope
  -> [VS CppSVar]
  -> MS CppSBody
  -> MS CppSStatement
cppFuncDecDef v scp ps bod = do
  vr <- zoom lensMStoVS v
  modify $ useVarName $ variableName vr
  modify $ setVarScope (variableName vr) (cppSScp $ scopeData scp)
  pms <- mapM (zoom lensMStoVS) ps
  b <- bod
  pure $
    CppSStmt ( type' (variableType vr) <+> RC.variable vr <+> equals <+> cppLambdaDec <+>
      parens (hicat listSep' $
        zipWith (<+>) (type' . variableType <$> pms) (RC.variable <$> pms)) <+>
      bodyStart $$ indent (RC.body b) $$ bodyEnd
    , Semi)

cppPrint
  :: (ValueElim val)
  => Bool -> VS val -> VS val -> MS CppSStatement
cppPrint newLn pf vl = do
  e <- zoom lensMStoVS end
  printFn <- zoom lensMStoVS pf
  v <- zoom lensMStoVS vl
  pure $
    CppSStmt (RC.value printFn <+> streamL <+> pars v (RC.value v) <+> e, Semi)
  where pars v = if any (< 9) (valuePrec v) then parens else id
        end = if newLn then addIOStreamImport (pure $ streamL <+> text endl)
          else pure empty

cppThrowDoc :: CppSVal -> Doc
cppThrowDoc errMsg = throwLabel <> parens (RC.value errMsg)

cppTryCatch :: (BodyElim bod) => bod -> bod -> Doc
cppTryCatch tb cb = vcat [
  tryLabel <+> lbrace,
  indent $ RC.body tb,
  rbrace <+> catchLabel <+> parens catchAll <+> lbrace,
  indent $ RC.body cb,
  rbrace]

cppAssert :: (ValueElim val) => val -> val -> Doc
cppAssert condition errorMessage = vcat [
  text "assert(" <> RC.value condition <+> text "&&" <+> RC.value errorMessage <> text ")" <> semi
  ]

cppDiscardInput
  :: Char -> VS CppSVal -> MS CppSStatement
cppDiscardInput sep inFn = valStmt $ ignoreFunc sep inFn

cppInput
  :: VS CppSVar
  -> VS CppSVal
  -> MS CppSStatement
cppInput vr i = addAlgorithmImport $ addLimitsImport $ do
  v <- zoom lensMStoVS vr
  inFn <- zoom lensMStoVS i
  multi
    [ pure $ CppSStmt (RC.value inFn <+> streamR <+> RC.variable v, Semi)
    , valStmt $ ignoreFunc '\n' i
    ]

cppOpenFile
  ::  Label
  -> VS CppSVar
  -> VS CppSVal
  -> MS CppSStatement
cppOpenFile mode f n = valStmt $ objMethodCall void (valueOf f) cppOpen [n,
  mkStateVal void $ text mode]

cppPointerParamDoc
  :: (InternalVarElim var, InternalTypeElim typ, VariableElim var typ)
  => var -> Doc
cppPointerParamDoc v = type' (variableType v) <+> cppPtr <> RC.variable v

cppsMethod
  :: [Doc]
  -> Label
  -> Label
  -> CppSType
  -> [CppSParam]
  -> CppSBody
  -> Doc
cppsMethod is n c t ps b = emptyIfEmpty (RC.body b <> initList) $
  vcat [ttype <+> text (c `nmSpcAccess` n) <> parens (parameterList
    ps) <+> emptyIfEmpty initList (colon <+> initList) <+> bodyStart,
  indent (RC.body b),
  bodyEnd]
  where ttype | isDtor n = empty
              | otherwise = type' t
        initList = hicat listSep' is

cppConstructor
  :: [MS CppSParam]
  -> NamedArgs CppSVar CppSVal
  -> MS CppSBody
  -> MS CppSMethod
cppConstructor ps is b = getClassName >>=
  (\n -> join $ (\tp pms ivars ivals
  bod -> if null is then CP.constructor n ps is b else modify (setVisibility Pub) >>
  pure (CppSMthd $ mthd Pub (cppsMethod (zipWith (\ivar ival -> RC.variable
  ivar <> parens (RC.value ival)) ivars ivals) n n tp pms bod))) <$> construct
  n <*> sequence ps <*> mapM (zoom lensMStoVS . fst) is <*> mapM (zoom
  lensMStoVS . snd) is <*> b)

cppsFunction
  :: Label
  -> CppSType
  -> [CppSParam]
  -> CppSBody
  -> Doc
cppsFunction n t ps b = vcat [
  type' t <+> text n <> parens (parameterList ps) <+> bodyStart,
  indent (RC.body b),
  bodyEnd]

cppsIntFunc
  :: (CppSType -> [CppSParam] -> CppSBody -> Doc)
  -> CppSVisibility
  -> MS CppSType
  -> [MS CppSParam]
  -> MS CppSBody
  -> MS CppSMethod
cppsIntFunc f s t ps b = do
  modify (setVisibility (snd $ cppSVis s))
  tp <- t
  pms <- sequence ps
  CppSMthd . mthd (snd $ cppSVis s) . f tp pms <$> b

cpphIntFunc
  :: Label
  -> CppHVisibility
  -> attch
  -> MS (CppHType)
  -> [MS (CppHParam)]
  -> MS (CppHBody)
  -> MS (CppHMethod)
cpphIntFunc n s _ t ps _ = do
    modify (setVisibility (snd $ cppHVis s))
    tp <- t
    pms <- sequence ps
    pure $ CppHMthd $ mthd (snd $ cppHVis s) $ cpphFunc n tp pms

cpphFunc
  :: (ParamElim param typ)
  => Label -> CppHType -> [param] -> Doc
cpphFunc n t ps = (if isDtor n then empty else type' t) <+>
  text n <> parens (parameterList ps) <> endStatement

cpphMethod
  :: Label
  -> CppHType
  -> CppHAttachment
  -> [CppHParam]
  -> Doc
cpphMethod n t a ps = let attchDoc = RC.perm a
  in attchDoc <+> (if isDtor n then empty else type' t) <+> text n
    <> parens (parameterList ps) <> endStatement

cppCommentedFunc
  :: (StatementElim stmt)
  => FileType -> MS stmt -> MS MethodData -> MS MethodData
cppCommentedFunc ft cmt fn = do
  f <- fn
  mn <- getCurrMainFunc
  scp <- getVisibility
  cmnt <- cmt
  let cf = pure ((mthd scp . R.commentedItem
        (statement cmnt) . mthdDoc) f)
      ret Source = if mn then cf else pure f
      ret Header = if mn then pure f else cf
      ret Combined = error "Combined passed to cppCommentedFunc"
  ret ft

cppsStateVarDef
  :: Doc
  -> CppSVisibility
  -> CppSAttachment
  -> VS CppSVar
  -> VS CppSVal
  -> CSStateVar CppSStateVar
cppsStateVarDef cns s p vr' vl' = do
  vr <- zoom lensCStoVS vr'
  vl <- zoom lensCStoVS vl'
  n <- zoom lensCStoMS getClassName
  pure $ (CppSSV .: svd) (snd (cppSVis s))
    (onAttachment (binding p) (cns <+> type' (variableType vr) <+>
      text n `nmSpcAccess'` RC.variable vr <+> equals <+> RC.value vl <>
      endStatement) empty)

cppForEach
  :: Doc
  -> Doc
  -> Doc
  -> Doc
  -> VS CppSVar
  -> VS CppSVal
  -> MS CppSBody
  -> MS CppSStatement
cppForEach bStart bEnd forEachLabel inLbl e' v' b' = do
  e <- zoom lensMStoVS e'
  v <- zoom lensMStoVS v'
  b <- b'
  pure $ CppSStmt
    (vcat
      [ forEachLabel <+>
          parens (
            (text cppConst <+> type' (variableType e) <+> text "&") <>
            RC.variable e <+> inLbl <+> RC.value v
          ) <+>
          bStart
      , indent $ RC.body b
      , bEnd
      ], Empty)

cppLitSet
  :: (RenderValue var val typ, ValueElim val)
  => (VS typ -> VS typ) -> VS typ -> [VS val] -> VS val
cppLitSet f t' es' = do
  es <- sequence es'
  lt <- f t'
  mkVal lt ( braces (valueList es))

cpphStateVarDef
  :: Doc
  -> CppHAttachment
  -> VS (CppHVar)
  -> VS (CppHVal)
  -> CS Doc
cpphStateVarDef s p vr vl = onStateValue (R.stateVar s (RC.perm p) .
  statement) (zoom lensCStoMS $ onAttachment (binding p)
  (varDec vr local) (varDecDef vr local vl))

cpphVarsFuncsList
  :: VisibilityTag
  -> [CppHStateVar]
  -> [CppHMethod]
  -> Doc
cpphVarsFuncsList st vs fs =
  let visVs = [RC.stateVar v | v <- vs, getStVarScp (cppHStateVar v) == st]
      visFs = [RC.method f | f <- fs, getMthdScp (cppHMethod f) == st]
  in vcat $ visVs P.<> ((if null visVs then empty else blank) : visFs)

cppsClass
  :: [CppSStateVar]
  -> [CppSMethod]
  -> CppSClass
cppsClass vs fs = CppSClass $ vibcat $ vcat vars : funcs
  where vars = RC.stateVar <$> vs
        funcs = RC.method <$> fs

cpphClass
  :: Label
  -> ParentSpec
  -> [CppHStateVar]
  -> [CppHMethod]
  -> CppHVisibility
  -> CppHVisibility
  -> CppHClass
cpphClass n ps vars funcs pub priv = let
  pubs  = cpphVarsFuncsList Pub vars funcs
  privs = cpphVarsFuncsList Priv vars funcs
  ifEmptyPubs  = emptyIfEmpty pubs
  ifEmptyPrivs = emptyIfEmpty privs
  indLi = [ifEmptyPubs (RC.visibility pub <> colon), ifEmptyPubs (indent pubs),
          ifEmptyPubs (ifEmptyPrivs blank),
          ifEmptyPrivs (RC.visibility priv <> colon), ifEmptyPrivs (indent privs)]
  in (\p -> CppHClass $ vcat [
    classDec <+> text n <+> p <+> bodyStart,
    indentList indLi,
    bodyEnd <> endStatement]) ps

cppsInheritFunc :: Maybe Label -> ParentSpec
cppsInheritFunc n = cppInherit n (RC.visibility (public @CppSVisibility))

cpphInheritFunc :: Maybe Label -> ParentSpec
cpphInheritFunc n = cppInherit n (RC.visibility (public @CppHVisibility))

cppsImplementsFunc :: [Label] -> ParentSpec
cppsImplementsFunc is =
  (\p -> colon <+> hcat ((p <+>) . text <$> is)) (RC.visibility (public @CppSVisibility))

cpphImplementsFunc :: [Label] -> ParentSpec
cpphImplementsFunc is =
  (\p -> colon <+> hcat ((p <+>) . text <$> is)) (RC.visibility (public @CppHVisibility))

cppInOutCall
  :: (Label -> VS CppSType -> [VS CppSVal] -> VS CppSVal)
  -> Label
  -> [VS CppSVal]
  -> [VS CppSVar]
  -> [VS CppSVar]
  -> MS CppSStatement
cppInOutCall f n ins [out] [] = assign out $ f n (onStateValue variableType out)
  ins
cppInOutCall f n ins [] [out] = assign out $ f n (onStateValue variableType out)
  (valueOf out : ins)
cppInOutCall f n ins outs both = valStmt $ f n void (fmap valueOf both P.<> ins
  P.<> fmap valueOf outs)

cppsInOut
  :: (VS CppSType -> [MS CppSParam] -> MS CppSBody -> MS mthd)
  -> [VS CppSVar]
  -> [VS CppSVar]
  -> [VS CppSVar]
  -> MS CppSBody
  -> MS mthd
cppsInOut f ins [v] [] b = f
  (onStateValue variableType v)
  (cppInOutParams ins [v] [])
  (on3StateValues (CppSBody .:. surroundBody)
    (cppSStmt <$> varDec v local)
    (fmap cppSBody b)
    (fmap cppSStmt $ returnStmt $ valueOf v)
  )
cppsInOut f ins [] [v] b = f
  (onStateValue variableType v)
  (cppInOutParams ins [] [v])
  (on2StateValues (CppSBody .: appendToBody)
    (fmap cppSBody b)
    (fmap cppSStmt $ returnStmt $ valueOf v)
  )
cppsInOut f ins outs both b = f void (cppInOutParams ins outs both) b

cpphInOut
  :: (VS (CppHType) -> [MS (CppHParam)] -> MS (CppHBody) -> MS (mthd))
  -> [VS (CppHVar)]
  -> [VS (CppHVar)]
  -> [VS (CppHVar)]
  -> MS (CppHBody)
  -> MS (mthd)
cpphInOut f ins [v] [] b = f (onStateValue variableType v)
  (cppInOutParams ins [v] []) b
cpphInOut f ins [] [v] b = f (onStateValue variableType v)
  (cppInOutParams ins [] [v]) b
cpphInOut f ins outs both b = f void (cppInOutParams ins outs both) b

cppInOutParams
  :: (ParameterSym param var, TypeElim typ, VariableElim var typ)
  => [VS var]
  -> [VS var]
  -> [VS var]
  -> [MS param]
cppInOutParams ins [_] [] = getParam <$> ins
cppInOutParams ins [] [v] = getParam <$> v : ins
cppInOutParams ins outs both = fmap pointerParam both P.<> fmap getParam ins P.<>
  fmap pointerParam outs
