{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
-- | Implementations defined here are valid for any language renderer.
module Drasil.Shared.LanguageRenderer.LanguagePolymorphic (fileFromData,
  multiBody, block, multiBlock, obj, negateOp, csc, sec, cot, equalOp,
  notEqualOp, greaterOp, greaterEqualOp, lessOp, lessEqualOp, plusOp, minusOp,
  multOp, divideOp, moduloOp, varDecInit, var, classVar, instanceVarAccess,
  classVarAccessCheck, arrayElem, local, litChar, litDouble, litInt, litString,
  valueOf, arg, argsList, call, funcAppMixedArgs, newObjMixedArgs, lambda,
  objAccess, objMethodCall, func, get, set, listAccess, getFunc, setFunc,
  objDecNew, print, closeFile, ifCond, construct, param, method, getMethod,
  setMethod, initStmts, function, docFuncRepr, docFunc, buildClass,
  implementingClass, docClass, commentedClass, modFromData, fileDoc, docMod,
  OptionalSpace(..), defaultOptSpace, smartAdd, smartSub
) where

import Drasil.FileHandling.Legacy (indent)

import Drasil.Shared.CodeType (CodeType(..), ClassName)
import Drasil.Shared.InterfaceCommon (Label, Library, NamedArgs, MixedCall,
  MixedCtorCall, bodyStatements, oneLiner, VisibilitySym(..),
  VariableElim(variableName, variableType), ValueSym(valueType),
  NumericExpression((#+), (#-), (#/), sin, cos, tan), Comparison(..), funcApp,
  MultiStatement(multi), AssignStatement((&++)), (&=), TypeElim(..),
  TypeString(..), PrintConsole(printStr, printStrLn),
  PrintFile(printFile, printFileStr, printFileStrLn), ifNoElse, convType,
  BinderElim(..), getCodeType, getTypeString, ValueExpression, VariableValue,
  BlockSym, BodySym)
import qualified Drasil.Shared.InterfaceCommon as IC
import Drasil.GOOL.InterfaceGOOL (Initializers, CSStateVar, newObj,
  objMethodCallNoParams, ($.), AttachmentSym(..), SelfSym, OOVariableSym)
import qualified Drasil.GOOL.InterfaceGOOL as IG
import Drasil.Shared.RendererClassesCommon (InternalVarElim(variableBind),
  RenderValue(valFromData), RenderFunction(funcFromData),
  FunctionElim(functionType), StatementElim, MethodTypeSym(mType),
  RenderParam(paramFromData), RenderMethod(commentedFunc), BlockCommentSym(..),
  ValueElim (value), RenderVariable, RenderType(..))
import qualified Drasil.Shared.RendererClassesCommon as RC
import Drasil.GOOL.RendererClassesOO (OORenderSym, RenderFile(commentedMod),
  OORenderMethod(intMethod), RenderClass, ParentSpec)
import qualified Drasil.GOOL.RendererClassesOO as RO
import Drasil.Shared.AST (AttachmentTag(..), isSource, ScopeTag(Local),
  ScopeData, sd, FuncData(..))
import Drasil.Shared.Helpers (doubleQuotedText, vibcat, emptyIfEmpty, toState,
  onStateValue, on2StateValues, onStateList, getNestDegree, on2StateWrapped)
import Drasil.Shared.LanguageRenderer (dot, ifLabel, elseLabel, access, addExt,
  FuncDocRenderer, ClassDocRenderer, ModuleDocRenderer, getterName, setterName,
  valueList, namedArgList)
import qualified Drasil.Shared.LanguageRenderer as R
import Drasil.Shared.LanguageRenderer.Constructors (mkStateVal, mkVal,
  mkStateVar, mkVar, mkClassVar, VSOp, unOpPrec, compEqualPrec, compPrec,
  addPrec, multPrec)
import Drasil.Shared.State (VS, FS, CS, MS, lensFStoGS, lensMStoVS, lensCStoFS,
  currMain, currFileType, addFile, setMainMod, setModuleName, getModuleName,
  addParameter, getParameters, useVarName, setVarScope)

import Prelude hiding (print,sin,cos,tan,(<>))
import qualified Prelude as P ((<>))
import Data.Foldable (fold)
import Data.Maybe (maybeToList)
import Control.Monad.State (modify)
import Control.Lens ((^.), over)
import Control.Lens.Zoom (zoom)
import Text.PrettyPrint.HughesPJ (Doc, text, empty, render, (<>), (<+>), ($+$),
  parens, brackets, integer, vcat, comma, isEmpty, space)
import qualified Text.PrettyPrint.HughesPJ as D

-- Bodies --

multiBody :: (RC.BodyElim bod) => [MS (bod)] -> MS Doc
multiBody bs = onStateList vibcat $ onStateValue RC.body <$> bs

-- Blocks --

block
  :: (StatementElim stmt)
  => [MS stmt] -> MS Doc
block = onStateList (R.block . fmap RC.statement)

multiBlock :: (RC.BlockElim block) => [MS block] -> MS Doc
multiBlock bs = onStateList vibcat $ onStateValue RC.block <$> bs

-- Types --

obj :: (RenderType typ) => ClassName -> VS typ
obj n = typeFromData (Object n) n (text n)

-- Unary Operators --

negateOp :: VSOp
negateOp = unOpPrec "-"

csc
  ::
    ( ValueSym val typ
    , IC.Literal val typ
    , IC.NumericExpression val
    , TypeElim typ
    )
  => VS val -> VS val
csc v = valOfOne (valueType <$> v) #/ sin v

sec
  ::
    ( ValueSym val typ
    , IC.Literal val typ
    , IC.NumericExpression val
    , TypeElim typ
    )
  => VS val -> VS val
sec v = valOfOne (valueType <$> v) #/ cos v

cot
  ::
    ( ValueSym val typ
    , IC.Literal val typ
    , IC.NumericExpression val
    , TypeElim typ
    )
  => VS val -> VS val
cot v = valOfOne (valueType <$> v) #/ tan v

valOfOne :: (IC.Literal val typ, TypeElim typ) => VS typ -> VS val
valOfOne t = t >>= (getVal . getCodeType)
  where getVal Float = IC.litFloat 1.0
        getVal _ = IC.litDouble 1.0

-- Binary Operators --

smartAdd
  ::
    ( IC.TypeSym typ
    , NumericExpression val
    , RenderValue var val typ
    , ValueElim val
    )
  => VS val -> VS val -> VS val
smartAdd v1 v2 = do
  v1' <- v1
  v2' <- v2
  case (RC.valueInt v1', RC.valueInt v2') of
    (Just i1, Just i2) -> litInt (i1 + i2)
    (_, Just 0)        -> v1
    (_, Just i2) | i2 < 0 -> v1 #- litInt (negate i2)
    _                  -> v1 #+ v2

smartSub
  ::
    ( IC.TypeSym typ
    , IC.NumericExpression val
    , RenderValue var val typ
    , ValueElim val
    )
  => VS val -> VS val -> VS val
smartSub v1 v2 = do
  v1' <- v1
  v2' <- v2
  case (RC.valueInt v1', RC.valueInt v2') of
    (Just i1, Just i2) -> litInt (i1 - i2)
    (_, Just 0)        -> v1
    _                  -> v1 #- v2

equalOp :: VSOp
equalOp = compEqualPrec "=="

notEqualOp :: VSOp
notEqualOp = compEqualPrec "!="

greaterOp :: VSOp
greaterOp = compPrec ">"

greaterEqualOp :: VSOp
greaterEqualOp = compPrec ">="

lessOp :: VSOp
lessOp = compPrec "<"

lessEqualOp :: VSOp
lessEqualOp = compPrec "<="

plusOp :: VSOp
plusOp = addPrec "+"

minusOp :: VSOp
minusOp = addPrec "-"

multOp :: VSOp
multOp = multPrec "*"

divideOp :: VSOp
divideOp = multPrec "/"

moduloOp :: VSOp
moduloOp = multPrec "%"

-- Variables --

varDecInit
  :: (VariableElim var typ)
  => (scp -> ScopeData) -> var -> scp -> MS ()
varDecInit unwrap v scp = do
    modify $ useVarName (variableName v)
    modify $ setVarScope (variableName v) (unwrap scp)

var :: (RenderVariable var typ) => Label -> VS typ -> VS var
var n t = mkStateVar n t (R.var n)

classVar :: (RenderVariable var typ) => Label -> VS typ -> VS var
classVar n t = mkClassVar n t (R.var n)

-- | To be used in classVarAccess implementations. Throws an error if the variable is
-- not class-level since classVarAccess is for accessing class-level variables from a class
classVarAccessCheck :: (InternalVarElim var) => var -> var
classVarAccessCheck v = classVarCS (variableBind v)
  where classVarCS InstanceLevel = error
          "classVarAccess can only be used to access class-level variables"
        classVarCS ClassLevel = v

instanceVarAccess
  ::
    ( InternalVarElim var
    , RenderVariable var typ
    , ValueElim val
    , VariableElim var typ
    )
  => VS val -> VS var -> VS var
instanceVarAccess o' v' = do
  o <- o'
  v <- v'
  let instanceVarAccess' ClassLevel = error
        "Cannot access class-level variables through an object, use classVarAccess instead"
      instanceVarAccess' InstanceLevel = mkVar (render (value o) `access` variableName v)
        (variableType v) (R.instanceVarAccess (RC.value o) (RC.variable v))
  instanceVarAccess' (variableBind v)

arrayElem
  ::
    ( IC.TypeSym typ
    , ValueSym val typ
    , IC.IndexTranslator val
    , RenderVariable var typ
    , ValueElim val
    )
  => VS val -> VS val -> VS var
arrayElem arr' i' = do
  i <- IC.intToIndex i'
  arr <- arr'
  let vName = render (RC.value arr) P.<> "[" P.<> render (RC.value i) P.<> "]"
      vType = IC.innerType $ pure $ valueType arr
      vRender = RC.value arr <> brackets (RC.value i)
  mkStateVar vName vType vRender

-- Scope --
local :: ScopeData
local = sd Local

-- Values --

litChar
  :: (RenderValue var val typ, IC.TypeSym typ)
  => (Doc -> Doc) -> Char -> VS val
litChar f c = mkStateVal IC.char (f $ if c == '\n' then text "\\n" else D.char c)

litDouble
  :: (RenderValue var val typ, IC.TypeSym typ)
  => Double -> VS val
litDouble d = mkStateVal IC.double (D.double d)

litInt :: (RenderValue var val typ, IC.TypeSym typ) => Integer -> VS val
litInt i = valFromData Nothing (Just i) IC.int (integer i)

litString
  :: (RenderValue var val typ, IC.TypeSym typ)
  => String -> VS val
litString s = mkStateVal IC.string (doubleQuotedText s)

valueOf
  :: (InternalVarElim var, RenderValue var val typ, VariableElim var typ)
  => VS var -> VS val
valueOf v' = do
  v <- v'
  mkVal (variableType v) (RC.variable v)

arg
  :: (RenderValue var val typ, IC.TypeSym typ, ValueElim val)
  => VS val -> VS val -> VS val
arg n' args' = do
  n <- n'
  args <- args'
  s <- IC.string
  mkVal s (R.arg n args)

argsList :: (RenderValue var val typ, IC.TypeSym typ) => String -> VS val
argsList l = mkStateVal (IC.arrayType IC.string) (text l)

-- | First parameter is separator between name and value for named arguments,
-- rest similar to call from RendererClasses
call
  :: (InternalVarElim var, RenderValue var val typ, ValueElim val)
  => Doc -> Maybe Library -> Maybe Doc -> MixedCall var val typ
call sep lib o n t pas nas = do
  pargs <- sequence pas
  nms <- mapM fst nas
  nargs <- mapM snd nas
  let libDoc = maybe (text n) (text . (`access` n)) lib
      obDoc = fold o
  mkStateVal t $ obDoc <> libDoc <> parens (valueList pargs <>
    (if null pas || null nas then empty else comma) <+> namedArgList sep
    (zip nms nargs))

funcAppMixedArgs :: (RenderValue var val typ) => MixedCall var val typ
funcAppMixedArgs = RC.call Nothing Nothing

newObjMixedArgs
  :: (RenderValue var val typ, TypeString typ)
  => String -> MixedCtorCall var val typ
newObjMixedArgs s tp vs ns = do
  t <- tp
  RC.call Nothing Nothing (s P.<> getTypeString t) (pure t) vs ns

lambda
  ::
    ( BinderElim binder typ
    , RenderValue var val typ
    , IC.TypeSym typ
    , ValueSym val typ
    )
  => ([binder] -> val -> Doc)
  -> [VS (binder)]
  -> VS (val)
  -> VS (val)
lambda f ps' ex' = do
  ps <- sequence ps'
  ex <- ex'
  let ft = IC.funcType (pure . binderType <$> ps) (pure $ valueType ex)
  valFromData (Just 0) Nothing ft (f ps ex)

objAccess
  :: ( FunctionElim typ, RenderValue var val typ, ValueElim val)
  => VS val -> VS FuncData -> VS val
objAccess = on2StateWrapped (\v f-> mkVal (functionType f)
  (R.objAccess (RC.value v) (funcDoc f)))

objMethodCall
  :: (RenderValue var val typ, ValueElim val)
  => Label
  -> VS typ
  -> VS val
  -> [VS val]
  -> NamedArgs var val
  -> VS val
objMethodCall f t ob vs ns = ob >>= (\o -> RC.call Nothing
  (Just $ RC.value o <> dot) f t vs ns)

-- Functions --

func
  ::
    ( RenderFunction typ
    , ValueElim val
    , ValueExpression var val binder typ
    )
  => Label -> VS typ -> [VS val] -> VS FuncData
func l t vs = funcApp l t vs >>= ((`funcFromData` t) . R.func . RC.value)

get
  :: (RO.InternalGetSet var val typ, IG.OOFunctionSym val typ)
  => VS val -> VS var -> VS val
get v vToGet = v $. RO.getFunc vToGet

set
  ::
    ( ValueSym val typ
    , RO.InternalGetSet var val typ
    , IG.OOFunctionSym val typ
    )
  => VS val -> VS var -> VS val -> VS val
set v vToSet toVal = v $. RO.setFunc (onStateValue valueType v) vToSet toVal

-- TODO [Brandon Bosman, 06/10/2026]: Figure out what to do with this
listAccess
  :: ( IC.TypeSym typ
     , ValueSym val typ
     , IC.IndexTranslator val
     , RC.InternalListFunc val typ
     , FunctionElim typ
     , RenderFunction typ
     , RenderValue var val typ
     , TypeElim typ
     , ValueElim val
     )
  => VS val -> VS val -> VS val
listAccess v i = do
  v' <- v
  let i' = IC.intToIndex i
      t  = IC.innerType $ pure $ valueType v'
      checkType (List _) = RC.listAccessFunc t i'
      checkType (Set _) = RC.listAccessFunc t i'
      checkType (Array _) = i' >>=
                              (\ix -> funcFromData (brackets (RC.value ix)) t)
      checkType _ = error "listAccess called on non-list-type value"
  f <- checkType (getCodeType (valueType v'))
  mkVal (RC.functionType f) (RC.value v' <> funcDoc f)

getFunc
  :: (IG.OOFunctionSym val typ, VariableElim var typ)
  => VS var -> VS FuncData
getFunc v = v >>= (\vr -> IG.func (getterName $ variableName vr)
  (toState $ variableType vr) [])

setFunc
  :: (IG.OOFunctionSym val typ, VariableElim var typ)
  => VS typ -> VS var -> VS val -> VS FuncData
setFunc t v toVal = v >>= (\vr -> IG.func (setterName $ variableName vr) t
  [toVal])

-- Statements --

objDecNew
  ::
    ( IC.DeclStatement bod stmt var scope val
    , IG.OOValueExpression var val typ
    , VariableElim var typ
    )
  => VS var -> scope -> [VS val] -> MS stmt
objDecNew v scp vs = IC.varDecDef v scp (newObj (onStateValue variableType v) vs)

printList
  ::
    ( BlockSym block stmt
    , BodySym bod block
    , MultiStatement stmt
    , IC.ScopeSym scope
    , IC.DeclStatement bod stmt var scope val
    , AssignStatement stmt var val
    , IC.ControlStatement bod stmt var val
    , IC.TypeSym typ
    , IC.Literal val typ
    , NumericExpression val
    , Comparison val
    , IC.VariableSym var typ
    , IC.VariableValue var val
    , IC.List val
    )
  => Integer
  -> VS val
  -> (VS val -> MS stmt)
  -> (String -> MS stmt)
  -> (String -> MS stmt)
  -> MS stmt
printList n v prFn prStrFn prLnFn = multi [prStrFn "[",
  IC.for (IC.varDecDef i IC.local (IC.litInt 0))
    (IC.valueOf i ?< (IC.listSize v #- IC.litInt 1)) (i &++)
    (bodyStatements [prFn (IC.listAccess v (IC.valueOf i)), prStrFn ", "]),
  ifNoElse [(IC.listSize v ?> IC.litInt 0, oneLiner $
    prFn (IC.listLast v))],
  prLnFn "]"]
  where l_i = "list_i" P.<> show n
        i = IC.var l_i IC.int

printSet
  ::
    ( BlockSym block stmt
    , BodySym bod block
    , MultiStatement stmt
    , IC.ControlStatement bod stmt var val
    , IC.VariableSym var typ
    , IC.VariableValue var val
    )
  => Integer
  -> VS val
  -> (VS val -> MS stmt)
  -> (String -> MS stmt)
  -> (String -> MS stmt)
  -> VS typ
  -> MS stmt
printSet n v prFn prStrFn prLnFn s = multi [prStrFn "{ ",
  IC.forEach i v
    (bodyStatements [prFn (IC.valueOf i),prStrFn " "]),
  prLnFn "}"]
  where set_i = "set_i" P.<> show n
        i = IC.var set_i s

printObj :: ClassName -> (String -> MS stmt) -> MS stmt
printObj n prLnFn = prLnFn $ "Instance of " P.<> n P.<> " object"

print
  ::
    ( BlockSym block stmt
    , BodySym bod block
    , MultiStatement stmt
    , PrintConsole stmt val
    , PrintFile stmt val
    , IC.ScopeSym scope
    , IC.DeclStatement bod stmt var scope val
    , AssignStatement stmt var val
    , IC.ControlStatement bod stmt var val
    , ValueSym val typ
    , IC.Literal val typ
    , NumericExpression val
    , Comparison val
    , IC.VariableSym var typ
    , IC.VariableValue var val
    , IC.List val
    , IC.TypeSym typ
    , TypeElim typ
    , RC.InternalIOStmt stmt val
    )
  => Bool -> Maybe (VS val) -> VS val -> VS val -> MS stmt
print newLn f printFn v = zoom lensMStoVS v >>= print' . getCodeType . valueType
  where print' (List t) = printList (getNestDegree 1 t) v prFn prStrFn prLnFn
        print' (Object n) = printObj n prLnFn
        print' (Set t) = printSet (getNestDegree 1 t) v prFn prStrFn prLnFn (convType t)
        print' _ = RC.printSt newLn f printFn v
        prFn = maybe IC.print printFile f
        prStrFn = maybe printStr printFileStr f
        prLnFn = if newLn then maybe printStrLn printFileStrLn f else maybe
          printStr printFileStr f

closeFile
  ::
    ( IC.TypeSym typ
    , IG.InternalValueExp var val typ
    , IC.ValueStatement stmt val
    )
  => Label -> VS val -> MS stmt
closeFile n f = IC.valStmt $ objMethodCallNoParams IC.void f n

newtype OptionalSpace = OSpace {oSpace :: Doc}

defaultOptSpace :: OptionalSpace
defaultOptSpace = OSpace {oSpace = space}

optSpaceDoc :: OptionalSpace -> Doc
optSpaceDoc OSpace {oSpace = sp} = sp

-- ControlStatements --

-- TODO [Brandon Bosman, 11/05/2026]: Split this up
-- 1st parameter is a Doc function to use on the render of each condition (i.e. parens)
-- 2nd parameter is the syntax for starting a block in an if-condition
-- 3rd parameter is the keyword for an else-if statement
-- 4th parameter is the syntax for ending a block in an if-condition
-- 5th parameter is the syntax for ending an if-statement
ifCond
  :: (Doc -> Doc)
  -> Doc
  -> OptionalSpace
  -> Doc
  -> Doc
  -> Doc
  -> [(Doc, Doc)]
  -> Doc
  -> Doc
ifCond _ _ _ _ _ _ [] _ = error "if condition created with no cases"
ifCond f ifStart os elif bEnd ifEnd (c:cs) eBody =
    let ifSect (v, b) = (\val bd -> vcat [
          ifLabel <+> f val <> optSpaceDoc os <> ifStart,
          indent bd,
          bEnd]) v b
        elseIfSect (v, b) = (\val bd -> vcat [
          elif <+> f val <> optSpaceDoc os <> ifStart,
          indent bd,
          bEnd]) v b
        elseSect = (\bd -> emptyIfEmpty bd (vcat [
          elseLabel <> optSpaceDoc os <> ifStart,
          indent bd,
          bEnd]) $+$ ifEnd) eBody
    in vcat (ifSect c : fmap elseIfSect cs P.<> [elseSect])

-- Methods --

construct :: (RenderType typ) => Label -> MS typ
construct n = zoom lensMStoVS $ typeFromData (Object n) n empty

param
  :: (RenderParam param var, VariableElim var typ)
  => (var -> Doc) -> VS var -> MS param
param f v' = do
  v <- zoom lensMStoVS v'
  let n = variableName v
  modify $ addParameter n
  modify $ useVarName n
  paramFromData v' $ f v

method
  :: (MethodTypeSym typ, OORenderMethod mthd attch vis param bod typ)
  => Label
  -> vis
  -> attch
  -> VS typ
  -> [MS param]
  -> MS bod
  -> MS mthd
method n s p t = intMethod False n s p (mType t)

getMethod
  :: (OORenderSym file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => VS var -> MS mthd
getMethod v = zoom lensMStoVS v >>= (\vr -> method (getterName $ variableName
  vr) public instanceLevel (toState $ variableType vr) [] getBody)
  where getBody = oneLiner $ IC.returnStmt (IC.valueOf $ IG.instanceVarSelf v)

setMethod
  :: (OORenderSym file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => VS var -> MS mthd
setMethod v = zoom lensMStoVS v >>= (\vr -> method (setterName $ variableName
  vr) public instanceLevel IC.void [IC.param v] setBody)
  where setBody = oneLiner $ IG.instanceVarSelf v &= IC.valueOf v

initStmts
  ::
    ( OOVariableSym var val typ
    , VariableValue var val
    , SelfSym var
    , AssignStatement stmt var val
    , BlockSym block stmt
    , BodySym bod block
    )
  => Initializers var val -> MS bod
initStmts = bodyStatements . fmap (\(vr, vl) -> IG.instanceVarSelf vr &= vl)

function
  ::
    ( AttachmentSym attch
    , MethodTypeSym typ
    , OORenderMethod mthd attch vis param bod typ
    )
  => Label -> vis -> VS typ -> [MS param] -> MS bod -> MS mthd
function n s t = RO.intFunc False n s classLevel (mType t)

docFuncRepr
  :: (BlockCommentSym stmt, RenderMethod mthd stmt)
  => FuncDocRenderer
  -> String
  -> [String]
  -> [String]
  -> MS mthd
  -> MS mthd
docFuncRepr f desc pComms rComms = commentedFunc (docComment $ onStateValue
  (\ps -> f desc (zip ps pComms) rComms) getParameters)

docFunc
  :: (BlockCommentSym stmt, RenderMethod mthd stmt)
  => FuncDocRenderer
  -> String
  -> [String]
  -> Maybe String
  -> MS mthd
  -> MS mthd
docFunc f desc pComms rComm = docFuncRepr f desc pComms (maybeToList rComm)

-- Classes --

buildClass
  :: (RenderClass cls stvr mthd vis stmt, VisibilitySym vis)
  => (Maybe Label -> ParentSpec)
  -> Maybe Label
  -> [CSStateVar stvr]
  -> [MS mthd]
  -> [MS mthd]
  -> CS cls
buildClass inherit p stVars constructors methods = do
  n <- zoom lensCStoFS getModuleName
  RO.intClass n public (inherit p) stVars constructors methods

implementingClass
  :: (RenderClass cls stvr mthd vis stmt, VisibilitySym vis)
  => ([Label] -> ParentSpec)
  -> Label
  -> [Label]
  -> [CSStateVar stvr]
  -> [MS mthd]
  -> [MS mthd]
  -> CS cls
implementingClass implements n is = RO.intClass n public (implements is)

docClass
  :: (RenderClass cls stvr mthd vis stmt, BlockCommentSym stmt)
  => ClassDocRenderer -> String -> CS cls -> CS cls
docClass cdr d = RO.commentedClass (docComment $ toState $ cdr d)

commentedClass
  :: (RC.StatementElim stmt, RO.ClassElim cls)
  => CS stmt -> CS cls -> CS Doc
commentedClass = on2StateValues (\cmt cs -> R.commentedItem
  (RC.statement cmt) (RO.class' cs))

-- Modules --

modFromData :: Label -> (Doc -> mod) -> FS Doc -> FS mod
modFromData n f d = modify (setModuleName n) >> onStateValue f d

-- Files --

fileDoc
  :: (RenderFile file mod stmt)
  => String -> FS mod -> FS file
fileDoc ext mdl = do
  m <- mdl
  nm <- getModuleName
  let fp = addExt ext nm
  RO.fileFromData fp (toState m)

-- | Generates a file for a documented module.
--   mdr is a function that takes description, author, and module name and
--                                                     returns a doc comment
--   e is the file extension
--   d is the description (I think)
--   a is a list of authors
--   dt is the date
--   fl is the file
docMod
  :: (BlockCommentSym stmt, RenderFile file mod stmt)
  => ModuleDocRenderer
  -> String
  -> String
  -> String
  -> [String]
  -> String
  -> FS file
  -> FS file
docMod mdr e wm d a dt fl = commentedMod fl (docComment $ mdr wm d a dt . addExt e
  <$> getModuleName)

fileFromData
  :: (RO.ModuleElim mod)
  => (FilePath -> mod -> file) -> FilePath -> FS mod -> FS file
fileFromData f fpath mdl' = do
  -- Add this file to list of files as long as it is not empty
  mdl <- mdl'
  modify (\s -> if isEmpty (RO.module' mdl)
    then s
    else over lensFStoGS (addFile (s ^. currFileType) fpath) $
      -- If this is the main source file, set it as the main module in the state
      if s ^. currMain && isSource (s ^. currFileType)
        then over lensFStoGS (setMainMod fpath) s
        else s)
  pure $ f fpath mdl
