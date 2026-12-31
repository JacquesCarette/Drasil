{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE DerivingVia #-}
-- | MVP renderer for logging statements.
module Drasil.Shared.LanguageRenderer.LoggingFor (LoggingFor(..), LoggingRepr(..)) where

import Drasil.Shared.InterfaceCommon
import qualified Drasil.GProc.InterfaceProc as P
import qualified Drasil.GOOL.InterfaceGOOL as G
import Drasil.Shared.State

import Prelude hiding (print, break, pi, log, floor, sin, cos, tan, exp)
import Control.Lens (zoom)
import Data.Kind (Type)
import Control.Monad.State
import Data.Bifunctor (bimap)
import Drasil.Shared.CodeType (CodeType)
import Drasil.Shared.AST (FuncData)

newtype LoggingFor (r :: Type -> Type) a = LC {unLC :: r a}
  deriving newtype (Functor, Applicative, Monad)

newtype LoggingRepr a = LR {unLR :: a}

class LiftLogging u l | l -> u where
  liftLogging :: u -> l
  lowerLogging :: l -> u

instance
  ( LiftLogging u1 l1
  , LiftLogging u2 l2
  ) => LiftLogging (u1 -> u2) (l1 -> l2) where
  liftLogging k = liftLogging . k . lowerLogging
  lowerLogging k = lowerLogging . k . liftLogging

instance (Monad r) => LiftLogging (r a) (LoggingFor r (LoggingRepr a)) where
  lowerLogging x' = do
    x <- unLC x'
    pure $ unLR x
  liftLogging x = LC (LR <$> x)

instance (LiftLogging u l) => LiftLogging (State s u) (State s l) where
  liftLogging = fmap liftLogging
  lowerLogging = fmap lowerLogging

instance (LiftLogging u l) => LiftLogging (Maybe u) (Maybe l) where
  liftLogging = fmap liftLogging
  lowerLogging = fmap lowerLogging

instance {-# OVERLAPPABLE #-} (LiftLogging u l) => LiftLogging [u] [l] where
  liftLogging = fmap liftLogging
  lowerLogging = fmap lowerLogging

instance LiftLogging String String where
  liftLogging = id
  lowerLogging = id

instance LiftLogging Integer Integer where
  liftLogging = id
  lowerLogging = id

instance LiftLogging Char Char where
  liftLogging = id
  lowerLogging = id

instance LiftLogging Double Double where
  liftLogging = id
  lowerLogging = id

instance LiftLogging Float Float where
  liftLogging = id
  lowerLogging = id

instance LiftLogging CodeType CodeType where
  liftLogging = id
  lowerLogging = id

instance LiftLogging FuncData FuncData where
  liftLogging = id
  lowerLogging = id

instance {-# OVERLAPPING #-} LiftLogging (r FuncData) (LoggingFor r FuncData) where
  liftLogging = LC
  lowerLogging = unLC

instance
  ( LiftLogging u1 l1
  , LiftLogging u2 l2
  ) => LiftLogging (u1, u2) (l1, l2) where
  liftLogging = bimap liftLogging liftLogging
  lowerLogging = bimap lowerLogging lowerLogging

-- TODO [Brandon Bosman, 06/19/2026]: This should be passed down from drasil-code
varLogFile :: (TypeSym r typ, VariableSym r var typ) => VS (r var)
varLogFile = var "outfile" outfile

valLogFile
  :: (TypeSym r typ, VariableSym r var typ, VariableValue r var val)
  => VS (r val)
valLogFile = valueOf varLogFile

-- TODO [Brandon Bosman, 06/19/2026]: This should be passed down from drasil-code
logName :: (Literal r val typ) => VS (r val)
logName = litString "log.txt"

logVarUpdate
  ::
    ( Monad r
    , FileHandling r stmt var val
    , PrintFile r stmt val
    , TypeSym r typ
    , VariableSym r var typ
    , VariableValue r var val
    , VariableElim r var typ
    , Literal r val typ
    )
  => VS ((LoggingFor r) (LoggingRepr var)) -> [MS (r stmt)]
logVarUpdate x =
  [ openFileA varLogFile logName
  , do
      x' <- variableName . lowerLogging <$> zoom lensMStoVS x
      printFileStr valLogFile $ "var '" <> x' <> "' assigned "
  , printFile valLogFile $ valueOf (lowerLogging x)
  , do
      modName <- zoom lensMStoFS getModuleName
      printFileStrLn valLogFile $ " in module " <> modName
  , closeFile valLogFile
  ]

instance
  ( Monad r
  , MultiStatement r stmt
  , AssignStatement r stmt var val
  , FileHandling r stmt var val
  , PrintFile r stmt val
  , TypeSym r typ
  , VariableSym r var typ
  , VariableValue r var val
  , VariableElim r var typ
  , Literal r val typ
  ) => AssignStatement (LoggingFor r) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  (&-=) = liftLogging (&-=)
  (&+=) = liftLogging (&+=)
  (&++) = liftLogging (&++)
  (&--) = liftLogging (&--)
  assign x e = liftLogging $ multi $
    assign (lowerLogging x) (lowerLogging e)
    : logVarUpdate x

instance (Monad r, List r val) => List (LoggingFor r) (LoggingRepr val) where
  listSize = liftLogging listSize
  listAccess = liftLogging listAccess
  listAccessFromEnd = liftLogging listAccessFromEnd
  indexOf = liftLogging indexOf

instance
  ( Monad r
  , ListStatement r stmt val
  ) => ListStatement (LoggingFor r) (LoggingRepr stmt) (LoggingRepr val) where
  listAdd = liftLogging listAdd
  listAppend = liftLogging listAppend
  listSet = liftLogging listSet -- TODO [Brandon Bosman, 06/23/2026]: Add logging
                                -- (Can't right now because RC.value isn't exposed)

instance
  ( Monad r
  , MultiStatement r stmt
  , DeclStatement r bod stmt var scope val
  , FileHandling r stmt var val
  , PrintFile r stmt val
  , TypeSym r typ
  , VariableSym r var typ
  , VariableValue r var val
  , VariableElim r var typ
  , Literal r val typ
  ) => DeclStatement (LoggingFor r) (LoggingRepr bod) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr scope) (LoggingRepr val) where
  varDec = liftLogging varDec
  varDecDef vr scp vl = liftLogging $ multi $
    varDecDef (lowerLogging vr) (lowerLogging scp) (lowerLogging vl)
    : logVarUpdate vr
  listDec = liftLogging listDec
  listDecDef vr scp vls = liftLogging $
    listDecDef (lowerLogging vr) (lowerLogging scp) (lowerLogging vls)
  setDec = liftLogging setDec
  setDecDef vr scp vl = liftLogging $
    setDecDef (lowerLogging vr) (lowerLogging scp) (lowerLogging vl)
  arrayDec = liftLogging arrayDec
  arrayDecDef vr scp vls = liftLogging $
    arrayDecDef (lowerLogging vr) (lowerLogging scp) (lowerLogging vls)
  constDecDef cnst scp vl = liftLogging $ multi $
    constDecDef (lowerLogging cnst) (lowerLogging scp) (lowerLogging vl)
    : logVarUpdate cnst
  funcDecDef = liftLogging funcDecDef

instance
  ( Monad r
  , PrintConsole r stmt val
  ) => PrintConsole (LoggingFor r) (LoggingRepr stmt) (LoggingRepr val) where
  print = liftLogging print
  printLn = liftLogging printLn
  printStr = liftLogging printStr
  printStrLn = liftLogging printStrLn

instance
  ( Monad r
  , MultiStatement r stmt
  , FileHandling r stmt var val
  , PrintFile r stmt val
  , ReadConsole r stmt var
  , TypeSym r typ
  , VariableSym r var typ
  , VariableValue r var val
  , VariableElim r var typ
  , Literal r val typ
  ) => ReadConsole (LoggingFor r) (LoggingRepr stmt) (LoggingRepr var) where
  getInput vr = liftLogging $ multi $
    getInput (lowerLogging vr) : logVarUpdate vr
  discardInput = liftLogging discardInput

instance
  (Monad r, FileHandling r stmt var val)
  => FileHandling (LoggingFor r) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  openFileR = liftLogging openFileR
  openFileW = liftLogging openFileW
  openFileA = liftLogging openFileA
  closeFile = liftLogging closeFile

instance
  (Monad r, PrintFile r stmt val)
  => PrintFile (LoggingFor r) (LoggingRepr stmt) (LoggingRepr val) where
  printFile = liftLogging printFile
  printFileLn = liftLogging printFileLn
  printFileStr = liftLogging printFileStr
  printFileStrLn = liftLogging printFileStrLn

instance
  ( Monad r
  , MultiStatement r stmt
  , FileHandling r stmt var val
  , PrintFile r stmt val
  , ReadFile r stmt var val
  , TypeSym r typ
  , VariableSym r var typ
  , VariableValue r var val
  , VariableElim r var typ
  , Literal r val typ
  ) => ReadFile (LoggingFor r) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  getFileInput file vr = liftLogging $ multi $
    getFileInput (lowerLogging file) (lowerLogging vr)
    : logVarUpdate vr
  discardFileInput = liftLogging discardFileInput
  getFileInputLine = liftLogging getFileInputLine
  discardFileLine = liftLogging discardFileLine
  getFileInputAll = liftLogging getFileInputAll

instance
  ( Monad r
  , MultiStatement r stmt
  , StringStatement r stmt var val
  , FileHandling r stmt var val
  , PrintFile r stmt val
  , TypeSym r typ
  , VariableSym r var typ
  , VariableValue r var val
  , VariableElim r var typ
  , Literal r val typ
  ) => StringStatement (LoggingFor r) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  stringSplit chr vr str  = liftLogging $
    stringSplit (lowerLogging chr) (lowerLogging vr) (lowerLogging str)
  stringListVals vrs strs  = liftLogging $
    stringListVals (lowerLogging vrs) (lowerLogging strs)
  stringListLists vrs strs = liftLogging $ multi $
    stringListLists (lowerLogging vrs) (lowerLogging strs)
    : concatMap logVarUpdate vrs

-- SharedProg Boilerplate

instance
  ( Monad r
  , VariableSym r var typ
  ) => VariableSym (LoggingFor r) (LoggingRepr var) (LoggingRepr typ) where
  var = liftLogging var
  constant = liftLogging constant
  extVar = liftLogging extVar

instance
  ( Monad r
  , TypeSym r typ
  ) => TypeSym (LoggingFor r) (LoggingRepr typ) where
  bool = liftLogging bool
  int = liftLogging int
  float = liftLogging float
  double = liftLogging double
  char = liftLogging char
  string = liftLogging string
  infile = liftLogging infile
  outfile = liftLogging outfile
  referenceType = liftLogging referenceType
  listType = liftLogging listType
  setType = liftLogging setType
  arrayType = liftLogging arrayType
  innerType = liftLogging innerType
  funcType = liftLogging funcType
  void = liftLogging void

instance
  ( Monad r
  , TypeElim r typ
  ) => TypeElim (LoggingFor r) (LoggingRepr typ) where
  getCodeType = liftLogging getCodeType

instance
  ( Monad r
  , TypeString r typ
  ) => TypeString (LoggingFor r) (LoggingRepr typ) where
  getTypeString = liftLogging getTypeString

instance
  ( Monad r
  , ValueSym r val typ
  ) => ValueSym (LoggingFor r) (LoggingRepr val) (LoggingRepr typ) where
  valueType = liftLogging valueType

instance
  ( Monad r
  , EmptyStatement r stmt
  ) => EmptyStatement (LoggingFor r) (LoggingRepr stmt) where
  emptyStmt = liftLogging emptyStmt

instance
  ( Monad r
  , MultiStatement r stmt
  ) => MultiStatement (LoggingFor r) (LoggingRepr stmt) where
  multi = liftLogging multi

instance
  ( Monad r
  , ValueStatement r stmt val
  ) => ValueStatement (LoggingFor r) (LoggingRepr stmt) (LoggingRepr val) where
  valStmt = liftLogging valStmt

instance
  ( Monad r
  , Argument r val
  ) => Argument (LoggingFor r) (LoggingRepr val) where
  pointerArg = liftLogging pointerArg

instance
  ( Monad r
  , Reference r val
  ) => Reference (LoggingFor r) (LoggingRepr val) where
  makeRef = liftLogging makeRef
  maybeDeref = liftLogging maybeDeref

instance
  ( Monad r
  , Array r var val
  ) => Array (LoggingFor r) (LoggingRepr var) (LoggingRepr val) where
  arrayElem = liftLogging arrayElem
  arrayLength = liftLogging arrayLength
  arrayCopy = liftLogging arrayCopy

instance
  ( Monad r
  , BinderSym r binder typ
  ) => BinderSym (LoggingFor r) (LoggingRepr binder) (LoggingRepr typ) where
  binder = liftLogging binder

instance
  ( Monad r
  , BooleanExpression r val
  ) => BooleanExpression (LoggingFor r) (LoggingRepr val) where
  (?!) = liftLogging (?!)
  (?&&) = liftLogging (?&&)
  (?||) = liftLogging (?||)

instance
  ( Monad r
  , CommandLineArgs r val
  ) => CommandLineArgs (LoggingFor r) (LoggingRepr val) where
  arg = liftLogging arg
  argsList = liftLogging argsList
  argExists = liftLogging argExists

instance
  ( Monad r
  , CommentStatement r stmt
  ) => CommentStatement (LoggingFor r) (LoggingRepr stmt) where
  comment = liftLogging comment

instance
  ( Monad r
  , Comparison r val
  ) => Comparison (LoggingFor r) (LoggingRepr val) where
  (?<) = liftLogging (?<)
  (?<=) = liftLogging (?<=)
  (?>) = liftLogging (?>)
  (?>=) = liftLogging (?>=)
  (?==) = liftLogging (?==)
  (?!=) = liftLogging (?!=)

instance
  ( Monad r
  , BlockSym r block stmt
  ) => BlockSym (LoggingFor r) (LoggingRepr block) (LoggingRepr stmt) where
  block = liftLogging block

instance
  ( Monad r
  , BodySym r bod block
  ) => BodySym (LoggingFor r) (LoggingRepr bod) (LoggingRepr block) where
  body = liftLogging body
  addComments = liftLogging addComments

instance
  ( Monad r
  , ControlStatement r bod stmt var val
  ) => ControlStatement (LoggingFor r) (LoggingRepr bod) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  break = liftLogging break
  continue = liftLogging continue
  returnStmt = liftLogging returnStmt
  throw = liftLogging throw
  ifCond = liftLogging ifCond
  switch = liftLogging switch
  ifExists = liftLogging ifExists
  for = liftLogging for
  forRange = liftLogging forRange
  forEach = liftLogging forEach
  while = liftLogging while
  tryCatch = liftLogging tryCatch
  assert = liftLogging assert

instance
  ( Monad r
  , ScopeSym r scope
  ) => ScopeSym (LoggingFor r) (LoggingRepr scope) where
  global = liftLogging global
  mainFn = liftLogging mainFn
  local = liftLogging local

instance
  ( Monad r
  , FuncAppStatement r stmt var val
  ) => FuncAppStatement (LoggingFor r) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  inOutCall = liftLogging inOutCall
  extInOutCall = liftLogging extInOutCall

instance
  ( Monad r
  , InternalList r block var val
  ) => InternalList (LoggingFor r) (LoggingRepr block) (LoggingRepr var) (LoggingRepr val) where
  listSlice' = liftLogging listSlice'

instance
  ( Monad r
  , Literal r val typ
  ) => Literal (LoggingFor r) (LoggingRepr val) (LoggingRepr typ) where
  litTrue = liftLogging litTrue
  litFalse = liftLogging litFalse
  litChar = liftLogging litChar
  litDouble = liftLogging litDouble
  litFloat = liftLogging litFloat
  litInt = liftLogging litInt
  litString = liftLogging litString
  litArray = liftLogging litArray
  litList = liftLogging litList
  litSet = liftLogging litSet

instance
  ( Monad r
  , MathConstant r val
  ) => MathConstant (LoggingFor r) (LoggingRepr val) where
  pi = liftLogging pi

instance
  ( Monad r
  , ParameterSym r param var
  ) => ParameterSym (LoggingFor r) (LoggingRepr param) (LoggingRepr var) where
  param = liftLogging param
  pointerParam = liftLogging pointerParam

instance
  ( Monad r
  , VisibilitySym r vis
  ) => VisibilitySym (LoggingFor r) (LoggingRepr vis) where
  private = liftLogging private
  public = liftLogging public

instance
  ( Monad r
  , MethodSym r mthd vis param bod var typ
  ) => MethodSym (LoggingFor r) (LoggingRepr mthd) (LoggingRepr vis) (LoggingRepr param) (LoggingRepr bod) (LoggingRepr var) (LoggingRepr typ) where
  docMain = liftLogging docMain
  function = liftLogging function
  mainFunction = liftLogging mainFunction
  docFunc = liftLogging docFunc
  inOutFunc = liftLogging inOutFunc
  docInOutFunc = liftLogging docInOutFunc

instance
  ( Monad r
  , NumericExpression r val
  ) => NumericExpression (LoggingFor r) (LoggingRepr val) where
  (#~) = liftLogging (#~)
  (#/^) = liftLogging (#/^)
  (#|) = liftLogging (#|)
  (#+) = liftLogging (#+)
  (#-) = liftLogging (#-)
  (#*) = liftLogging (#*)
  (#/) = liftLogging (#/)
  (#%) = liftLogging (#%)
  (#^) = liftLogging (#^)
  log = liftLogging log
  ln = liftLogging ln
  exp = liftLogging exp
  sin = liftLogging sin
  cos = liftLogging cos
  tan = liftLogging tan
  csc = liftLogging csc
  sec = liftLogging sec
  cot = liftLogging cot
  arcsin = liftLogging arcsin
  arccos = liftLogging arccos
  arctan = liftLogging arctan
  floor = liftLogging floor
  ceil = liftLogging ceil

instance (Monad r, Set r val) => Set (LoggingFor r) (LoggingRepr val) where
  contains = liftLogging contains
  setAdd = liftLogging setAdd
  setRemove = liftLogging setRemove
  setUnion = liftLogging setUnion

instance
  ( Monad r
  , ValueExpression r var val binder typ
  ) => ValueExpression (LoggingFor r) (LoggingRepr var) (LoggingRepr val) (LoggingRepr binder) (LoggingRepr typ) where
  inlineIf = liftLogging inlineIf
  funcAppMixedArgs = liftLogging funcAppMixedArgs
  extFuncAppMixedArgs = liftLogging extFuncAppMixedArgs
  libFuncAppMixedArgs = liftLogging libFuncAppMixedArgs
  lambda = liftLogging lambda
  notNull = liftLogging notNull

instance
  ( Monad r
  , VariableElim r var typ
  ) => VariableElim (LoggingFor r) (LoggingRepr var) (LoggingRepr typ) where
  variableName = liftLogging variableName
  variableType = liftLogging variableType

instance
  ( Monad r
  , VariableValue r var val
  ) => VariableValue (LoggingFor r) (LoggingRepr var) (LoggingRepr val) where
  valueOf = liftLogging valueOf

instance
  ( Monad r
  , IndexTranslator r val
  ) => IndexTranslator (LoggingFor r) (LoggingRepr val) where
  intToIndex = liftLogging intToIndex
  indexToInt = liftLogging indexToInt

instance
  ( Monad r
  , NativeVectorType r typ
  ) => NativeVectorType (LoggingFor r) (LoggingRepr typ) where
  vecType = liftLogging vecType

instance
  ( Monad r
  , NativeVector r val typ
  ) => NativeVector (LoggingFor r) (LoggingRepr val) (LoggingRepr typ) where
  litVec = liftLogging litVec
  vecScale = liftLogging vecScale
  vecAdd = liftLogging vecAdd
  vecIndex = liftLogging vecIndex
  vecDot = liftLogging vecDot
  vecMag = liftLogging vecMag
  vecUnit = liftLogging vecUnit

-- GProc

instance
  ( Monad r
  , P.ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ
  ) => P.ProcProg (LoggingFor r) (LoggingRepr prg) (LoggingRepr file) (LoggingRepr mod) (LoggingRepr mthd) (LoggingRepr vis) (LoggingRepr param) (LoggingRepr bod) (LoggingRepr block) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr scope) (LoggingRepr val) (LoggingRepr binder) (LoggingRepr typ)

instance
  ( Monad r
  , P.ModuleSym r mod mthd
  ) => P.ModuleSym (LoggingFor r) (LoggingRepr mod) (LoggingRepr mthd) where
  buildModule = liftLogging P.buildModule

instance
  ( Monad r
  , P.FileSym r file mod
  ) => P.FileSym (LoggingFor r) (LoggingRepr file) (LoggingRepr mod) where
  fileDoc = liftLogging P.fileDoc
  docMod = liftLogging P.docMod

instance
  ( Monad r
  , P.ProgramSym r prg file
  ) => P.ProgramSym (LoggingFor r) (LoggingRepr prg) (LoggingRepr file) where
  prog = liftLogging P.prog

-- GOOL

instance
  ( Monad r
  , G.OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
  ) => G.OOProg (LoggingFor r) (LoggingRepr prg) (LoggingRepr file) (LoggingRepr mod) (LoggingRepr cls) (LoggingRepr stvr) (LoggingRepr mthd) (LoggingRepr attch) (LoggingRepr vis) (LoggingRepr param) (LoggingRepr bod) (LoggingRepr block) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr scope) (LoggingRepr val) (LoggingRepr binder) (LoggingRepr typ)

instance
  ( Monad r
  , G.GetSet r var val
  ) => G.GetSet (LoggingFor r) (LoggingRepr var) (LoggingRepr val) where
  get = liftLogging G.get
  set = liftLogging G.set

instance
  ( Monad r
  , G.InternalValueExp r var val typ
  ) => G.InternalValueExp (LoggingFor r) (LoggingRepr var) (LoggingRepr val) (LoggingRepr typ) where
  objMethodCallMixedArgs' = liftLogging G.objMethodCallMixedArgs'
  classMethodCallMixedArgs' = liftLogging G.classMethodCallMixedArgs'

instance
  ( Monad r
  , G.OOTypeSym r typ
  ) => G.OOTypeSym (LoggingFor r) (LoggingRepr typ) where
  obj = liftLogging G.obj

instance
  ( Monad r
  , G.OOVariableSym r var val typ
  ) => G.OOVariableSym (LoggingFor r) (LoggingRepr var) (LoggingRepr val) (LoggingRepr typ) where
  classVar = liftLogging G.classVar
  classConst = liftLogging G.classConst
  classVarAccess = liftLogging G.classVarAccess
  extClassVarAccess = liftLogging G.extClassVarAccess
  instanceVarAccess = liftLogging G.instanceVarAccess

instance
  ( Monad r
  , DeclStatement (LoggingFor r) (LoggingRepr bod) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr scope) (LoggingRepr val)
  , G.OODeclStatement r stmt var scope val
  ) => G.OODeclStatement (LoggingFor r) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr scope) (LoggingRepr val) where
  objDecDef = liftLogging G.objDecDef
  objDecNew = liftLogging G.objDecNew
  extObjDecNew = liftLogging G.extObjDecNew

instance
  ( Monad r
  , G.OOFuncAppStatement r stmt var val
  ) => G.OOFuncAppStatement (LoggingFor r) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  selfInOutCall = liftLogging G.selfInOutCall

instance
  ( Monad r
  , G.OOValueExpression r var val typ
  ) => G.OOValueExpression (LoggingFor r) (LoggingRepr var) (LoggingRepr val) (LoggingRepr typ) where
  newObjMixedArgs = liftLogging G.newObjMixedArgs
  extNewObjMixedArgs = liftLogging G.extNewObjMixedArgs
  libNewObjMixedArgs = liftLogging G.libNewObjMixedArgs

instance
  ( Monad r
  , G.SelfSym r var
  ) => G.SelfSym (LoggingFor r) (LoggingRepr var) where
  self = liftLogging G.self

instance
  ( Monad r
  , G.OOFunctionSym r val typ
  ) => G.OOFunctionSym (LoggingFor r) (LoggingRepr val) (LoggingRepr typ) where
  func = liftLogging G.func
  objAccess = liftLogging G.objAccess

instance
  ( Monad r
  , G.ObserverPattern r stmt typ
  ) => G.ObserverPattern (LoggingFor r) (LoggingRepr stmt) (LoggingRepr typ) where
  notifyObservers = liftLogging G.notifyObservers

instance
  ( Monad r
  , G.AttachmentSym r attch
  ) => G.AttachmentSym (LoggingFor r) (LoggingRepr attch) where
  classLevel = liftLogging G.classLevel
  instanceLevel = liftLogging G.instanceLevel

instance
  ( Monad r
  , G.OOMethodSym r mthd attch vis param bod var val typ
  ) => G.OOMethodSym (LoggingFor r) (LoggingRepr mthd) (LoggingRepr attch) (LoggingRepr vis) (LoggingRepr param) (LoggingRepr bod) (LoggingRepr var) (LoggingRepr val) (LoggingRepr typ) where
  method = liftLogging G.method
  getMethod = liftLogging G.getMethod
  setMethod = liftLogging G.setMethod
  constructor = liftLogging G.constructor
  inOutMethod = liftLogging G.inOutMethod
  docInOutMethod = liftLogging G.docInOutMethod

instance
  ( Monad r
  , G.StateVarSym r stvr attch vis var val
  ) => G.StateVarSym (LoggingFor r) (LoggingRepr stvr) (LoggingRepr attch) (LoggingRepr vis) (LoggingRepr var) (LoggingRepr val) where
  stateVar = liftLogging G.stateVar
  stateVarDef = liftLogging G.stateVarDef
  constVar = liftLogging G.constVar

instance
  ( Monad r
  , G.ClassSym r cls stvr mthd
  ) => G.ClassSym (LoggingFor r) (LoggingRepr cls) (LoggingRepr stvr) (LoggingRepr mthd) where
  buildClass = liftLogging G.buildClass
  extraClass = liftLogging G.extraClass
  implementingClass = liftLogging G.implementingClass
  docClass = liftLogging G.docClass

instance
  ( Monad r
  , G.ModuleSym r mod cls mthd
  ) => G.ModuleSym (LoggingFor r) (LoggingRepr mod) (LoggingRepr cls) (LoggingRepr mthd) where
  buildModule = liftLogging G.buildModule

instance
  ( Monad r
  , G.FileSym r file mod
  ) => G.FileSym (LoggingFor r) (LoggingRepr file) (LoggingRepr mod) where
  fileDoc = liftLogging G.fileDoc
  docMod = liftLogging G.docMod

instance
  ( Monad r
  , G.ProgramSym r prg file
  ) => G.ProgramSym (LoggingFor r) (LoggingRepr prg) (LoggingRepr file) where
  prog = liftLogging G.prog

instance
  ( Monad r
  , G.StrategyPattern r bod block var val
  ) => G.StrategyPattern (LoggingFor r) (LoggingRepr bod) (LoggingRepr block) (LoggingRepr var) (LoggingRepr val) where
  runStrategy = liftLogging G.runStrategy
