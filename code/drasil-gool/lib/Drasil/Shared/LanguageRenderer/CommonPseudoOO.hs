-- | Implementations defined here are valid in some, but not all, language renderers
module Drasil.Shared.LanguageRenderer.CommonPseudoOO (
  int, constructor, doxFunc, doxClass, doxMod, modDoc', functionDoc, extVar,
  classVarAccess, indexOf, contains, containsInt, discardFileLine, intClass,
  funcType, buildModule, arrayType, pi, openFileA, docMain, mainFunction,
  buildModule', call', listAccessFunc', string, docInOutFunc, bindingError,
  extFuncAppMixedArgs, notNull, listDecDef, destructorError, stateVarDef,
  constVar, litArray, litSet, extraClass, listAccessFunc, doubleRender, double,
  openFileR, openFileW, stateVar, self, multiAssign, multiReturn, listDec,
  inOutCall, forLoopError, mainBody, inOutFunc, docInOutFunc', bool, floatRender,
  float, stringRender', string', inherit, implements, listSize, listSet,
  intToIndex, indexToInt, intToIndex', indexToInt', varDecDef,
  openFileR', openFileW', openFileA', argExists, global, setMethodCall
) where

import Utils.Drasil (stringList)

import Drasil.Shared.CodeType (CodeType(..))

import Drasil.Shared.InterfaceCommon (varDecDef, bool, extFuncAppMixedArgs,
  funcType, extVar, Label, Library, MixedCall, bodyStatements, oneLiner,
  TypeSym(infile, outfile, innerType), TypeElim(..), TypeString(..), getCodeType,
  getTypeString, VariableElim(variableName, variableType), ValueSym(valueType),
  Comparison(..), (&=), ValueStatement(valStmt), ControlStatement(returnStmt),
  VisibilitySym(..), funcApp, listSize, BlockSym)
import qualified Drasil.Shared.InterfaceCommon as IC
import Drasil.GOOL.InterfaceGOOL (CSStateVar, OOTypeSym(obj), AttachmentSym(..),
  Initializers, objMethodCallNoParams, objMethodCall)
import qualified Drasil.GOOL.InterfaceGOOL as IG
import Drasil.Shared.RendererClassesCommon (CommonRenderSym, RenderBody(..),
  RenderType(..), InternalTypeElim(..), RenderVariable(varFromData),
  InternalVarElim(variableBind), MethodTypeSym(mType),
  RenderMethod(commentedFunc, mthdFromData), BlockCommentSym(..))
import qualified Drasil.Shared.RendererClassesCommon as RC
import Drasil.Shared.Helpers (vibcat, toState, onStateValue, onStateList)
import Drasil.GOOL.RendererClassesOO (OORenderSym, OORenderMethod(intMethod),
  ParentSpec)
import qualified Drasil.GOOL.RendererClassesOO as RG
import Drasil.Shared.LanguageRenderer (listAccessFunc, array', args, array,
  listSep, access, mathFunc, ModuleDocRenderer, FuncDocRenderer, functionDox,
  classDox, moduleDox, variableList, valueList, intValue)
import qualified Drasil.Shared.LanguageRenderer as R
import Drasil.Shared.LanguageRenderer.Constructors (mkStateVal, mkStateVar,
  mkVar)
import Drasil.Shared.LanguageRenderer.LanguagePolymorphic (
  classVarAccessCheck, call, initStmts, docFunc, docFuncRepr, docClass,
  docMod, smartAdd, smartSub)
import Drasil.Shared.AST (VisibilityTag(..), ScopeTag(Global), ScopeData, sd,
  FuncData)
import Drasil.Shared.State (MS, VS, FS, CS, lensFStoCS, lensFStoMS, lensCStoMS,
  lensMStoVS, lensVStoMS, getClassName, getLangImports, getLibImports,
  getModuleImports, setClassName, setCurrMain, setMainDoc)

import Prelude hiding (print,pi,(<>))
import qualified Prelude as P ((<>))
import Data.List (sort, intercalate)
import Control.Monad.State (modify)
import Control.Lens.Zoom (zoom)
import Text.PrettyPrint.HughesPJ (Doc, text, empty, render, (<>), (<+>),
  brackets, colon, vcat)

-- Python, Java, C#, C++, and Swift --
-- | Convert an integer to an index in a 0-indexed language
--   Since GOOL is 0-indexed, no adjustments need be made
intToIndex :: VS val -> VS val
intToIndex = id

-- | Convert an index to an integer in a 0-indexed language
--   Since GOOL is 0-indexed, no adjustments need be made
indexToInt :: VS val -> VS val
indexToInt = id

-- Global for langauges that don't use declarations for them
global :: ScopeData
global = sd Global

-- Python, Java, C#, and C++ --

intRender :: String
intRender = "int"

int :: (RenderType typ) => VS typ
int = typeFromData Integer intRender (text intRender)

constructor
  :: (OORenderSym file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Label
  -> [MS param]
  -> Initializers var val
  -> MS bod
  -> MS mthd
constructor fName ps is b = getClassName >>= (\c -> intMethod False fName
  public instanceLevel (RG.construct c) ps (RC.multiBody [initStmts is, b]))

doxFunc
  :: (BlockCommentSym stmt, RenderMethod mthd stmt)
  => String -> [String] -> Maybe String -> MS mthd -> MS mthd
doxFunc = docFunc functionDox

doxClass
  :: (BlockCommentSym stmt, RG.RenderClass cls stvr mthd vis stmt)
  => String -> CS cls -> CS cls
doxClass = docClass classDox

doxMod
  :: (BlockCommentSym stmt, RG.RenderFile file mod stmt)
  => String
  -> String
  -> String
  -> [String]
  -> String
  -> FS file
  -> FS file
doxMod = docMod moduleDox

-- Python, Java, and C# --

classVarAccess
  ::
    ( InternalVarElim var
    , TypeString typ
    , InternalTypeElim typ
    , RenderVariable var typ
    , VariableElim var typ
    )
  => (Doc -> Doc -> Doc) -> VS typ -> VS var -> VS var
classVarAccess f c' v'= do
  c <- c'
  v <- v'
  vr <- varFromData
    (variableBind v) (getTypeString c `access` variableName v)
    (toState $ variableType v) (f (type' c) (RC.variable v))
  toState $ classVarAccessCheck vr

indexOf
  :: (TypeSym typ, IC.IndexTranslator val, IG.OOFunctionSym val typ)
  => Label -> VS val -> VS val -> VS val
indexOf f l v = IC.indexToInt $ IG.objAccess l (IG.func f IC.int [v])

contains
  :: (TypeSym typ, IG.OOFunctionSym val typ)
  => Label -> VS val -> VS val -> VS val
contains f s v = IG.objAccess s (IG.func f IC.bool [v])

containsInt
  :: forall val typ. (TypeSym typ, Comparison val, IG.OOFunctionSym val typ)
  => Label -> Label -> VS val -> VS val -> VS val
containsInt f fn s v = contains f s v ?!= IG.objAccess s (IG.func fn (IC.bool @typ) [])

discardFileLine
  ::
    ( TypeSym typ
    , IG.InternalValueExp var val typ
    , ValueStatement stmt val
    )
  => Label -> VS val -> MS stmt
discardFileLine n f = valStmt $ objMethodCallNoParams IC.string f n

-- | An internal function for creating a class.
--   Parameters: render function, class name, scope, parent, class variables,
--               constructor(s), methods
intClass
  :: (RC.MethodElim mthd, RG.StateVarElim stvr, RC.VisibilityElim vis)
  => (Label -> Doc -> Doc -> Doc -> Doc -> Doc)
  -> Label
  -> vis
  -> ParentSpec
  -> [CSStateVar stvr]
  -> [MS mthd]
  -> [MS mthd]
  -> CS Doc
intClass f n s i svrs cstrs mths = do
  modify (setClassName n)
  svs <- onStateList (R.stateVarList . fmap RG.stateVar) svrs
  ms <- onStateList (vibcat . fmap RC.method) (zoom lensCStoMS <$> (cstrs P.<> mths))
  pure $ f n i (RC.visibility s) svs ms

-- Python and C++ --

-- Parameters: Module name, Doc for imports, Doc to put at top of module (but
-- after imports), Doc to put at bottom of module, methods, classes
-- Renamed top to topDoc to fix shadowing error with RendererClassesOO top
buildModule
  :: (RG.ClassElim cls, RC.MethodElim mthd, RG.RenderMod mod)
  => Label
  -> FS Doc
  -> FS Doc
  -> FS Doc
  -> [MS mthd]
  -> [CS cls]
  -> FS mod
buildModule n imps topDoc bot fs cs = RG.modFromData n (do
  cls <- mapM (zoom lensFStoCS) cs
  fns <- mapM (zoom lensFStoMS) fs
  is <- imps
  tp <- topDoc
  bt <- bot
  pure $ R.module' is (vibcat (tp : fmap RG.class' cls))
    (vibcat (fmap RC.method fns P.<> [bt])))

-- Java and C# --

arrayType
  :: (TypeElim typ, TypeString typ, RenderType typ, InternalTypeElim typ)
  => VS typ -> VS typ
arrayType t' = do
  t <- t'
  typeFromData (Array (getCodeType t))
    (getTypeString t P.<> array) (type' t <> brackets empty)

pi :: (RC.RenderValue var val typ, TypeSym typ) => VS val
pi = mkStateVal IC.double (text $ mathFunc "PI")

openFileA
  ::
    ( IC.AssignStatement stmt var val
    , TypeSym typ
    , IC.Literal val typ
    )
  => (VS val -> VS typ -> VS val -> VS val)
  -> VS var
  -> VS val
  -> MS stmt
openFileA f vr vl = vr &= f vl outfile IC.litTrue

mainDesc, argsDesc :: String
mainDesc = "Controls the flow of the program"
argsDesc = "List of command-line arguments"

docMain
  :: (OORenderSym file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => MS bod -> MS mthd
docMain b = commentedFunc (docComment $ toState $ functionDox
  mainDesc [(args, argsDesc)] []) (IC.mainFunction b)

mainFunction
  :: ( AttachmentSym attch
     , TypeSym typ
     , RenderType typ
     , InternalTypeElim typ
     , IC.VariableSym var typ
     , MethodTypeSym typ
     , OORenderMethod mthd attch vis param bod typ
     , IC.ParameterSym param var
     , VisibilitySym vis
     )
  => VS typ -> Label -> MS bod -> MS mthd
mainFunction s n = RG.intFunc True n public classLevel (mType IC.void)
  [IC.param (IC.var args (s >>= (\argT -> typeFromData (List String)
  (render (type' argT) P.<> array) (type' argT <> array'))))]

-- | Used by the language renderers to build the module.
--   n is the module name
--   inc is the include
--   is is the import statements
--   ms is the class methods
--   cs is the classes
buildModule'
  :: (OORenderSym file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Label
  -> (String -> stmt)
  -> [Label]
  -> [MS mthd]
  -> [CS cls]
  -> FS mod
buildModule' n inc is ms cs = RG.modFromData n (do
  cls <- mapM (zoom lensFStoCS)
          (if null ms then cs else IG.buildClass Nothing [] [] ms : cs)
  lis <- getLangImports
  libis <- getLibImports
  mis <- getModuleImports
  pure $ vibcat [
    vcat (RC.statement . inc <$> (lis P.<> sort (is P.<> libis) P.<> mis)),
    vibcat (RG.class' <$> cls)])

-- Java and C++ --

-- | First parameter is language name, rest similar to call from RendererClassesCommon
call'
  :: (InternalVarElim var, RC.RenderValue var val typ, RC.ValueElim val)
  => String -> Maybe Library -> Maybe Doc -> MixedCall var val typ
call' l _ _ _ _ _ (_:_) = error $ namedArgError l
call' _ l o n t ps ns = call empty l o n t ps ns

namedArgError :: String -> String
namedArgError l = "Named arguments not supported in " P.<> l

listAccessFunc'
  :: (ValueSym val typ, IG.OOFunctionSym val typ, TypeElim typ)
  => Label -> VS typ -> VS val -> VS FuncData
listAccessFunc' f t i = IG.func f t [intValue i]

-- C# and C++ --

stringRender :: String
stringRender = "string"

string :: (RenderType typ) => VS typ
string = typeFromData String stringRender (text stringRender)

docInOutFunc
  :: (BlockCommentSym stmt, RenderMethod mthd stmt)
  => ([VS var] -> [VS var] -> [VS var] -> MS bod -> MS mthd)
  -> String
  -> [(String, VS var)]
  -> [(String, VS var)]
  -> [(String, VS var)]
  -> MS bod
  -> MS mthd
docInOutFunc f desc is [o] [] b = docFuncRepr functionDox desc (fst <$> is)
  [fst o] (f (snd <$> is) [snd o] [] b)
docInOutFunc f desc is [] [both] b = docFuncRepr functionDox desc (fst <$>
  both : is) [fst both] (f (snd <$> is) [] [snd both] b)
docInOutFunc f desc is os bs b = docFuncRepr functionDox desc (fst <$> bs P.<>
  is P.<> os) [] (f (snd <$> is) (snd <$> os) (snd <$> bs) b)

-- Python, Java, C#, and Swift --

bindingError :: String -> String
bindingError l = "AttachmentTag unimplemented in " P.<> l

notNull
  ::
    ( ValueSym val typ
    , Comparison val
    , IC.VariableSym var typ
    , IC.VariableValue var val
    )
  => String -> VS val -> VS val
notNull nil v = v ?!= IC.valueOf (IC.var nil $ onStateValue valueType v)

listDecDef
  ::
    ( IC.DeclStatement bod stmt var scope val
    , TypeSym typ
    , IC.Literal val typ
    , VariableElim var typ
    )
  => VS var -> scope -> [VS val] -> MS stmt
listDecDef v scp vals = do
  vr <- zoom lensMStoVS v
  let lst = IC.litList (innerType $ pure $ variableType vr) vals
  IC.varDecDef (pure vr) scp lst

setMethodCall
  :: (TypeSym typ, ValueSym val typ, IG.InternalValueExp var val typ)
  => Label -> VS val ->  VS val -> VS val
setMethodCall n a b = objMethodCall (innerType $ onStateValue valueType a) a n [b]

destructorError :: String -> String
destructorError l = "Destructors not allowed in " P.<> l

stateVarDef
  :: (OORenderSym file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => vis -> attch -> VS var -> VS val -> CS Doc
stateVarDef s p vr vl = zoom lensCStoMS $ onStateValue (R.stateVar
  (RC.visibility  s) (RG.perm p) . RC.statement)
  (IC.varDecDef vr IC.local vl)

constVar
  :: (CommonRenderSym mthd vis param bod block stmt var scope val binder typ)
  => Doc -> vis -> VS var -> VS val -> CS Doc
constVar p s vr vl = zoom lensCStoMS $ onStateValue (R.stateVar
  (RC.visibility s) p . RC.statement) (IC.constDecDef vr IC.local vl)

-- Python, Java, C++, and Swift --

litArray
  :: (RC.RenderValue var val typ, IC.TypeSym typ, RC.ValueElim val)
  => (Doc -> Doc) -> VS typ -> [VS val] -> VS val
litArray f t es = sequence es >>= (\elems -> mkStateVal (IC.arrayType t)
  (f $ valueList elems))

litSet
  :: (RC.RenderValue var val typ, IC.TypeSym typ, RC.ValueElim val)
  => (Doc -> Doc) -> (Doc -> Doc) -> VS typ -> [VS val] -> VS val
litSet f1 f2 t es = sequence es >>= (\elems -> mkStateVal (IC.arrayType t)
  (f1 $ f2 $ valueList elems))

-- Python, C#, C++, and Swift--

extraClass
  :: (RG.RenderClass cls stvr mthd vis stmt, VisibilitySym vis)
  => (Maybe Label -> ParentSpec)
  -> Label
  -> Maybe Label
  -> [CSStateVar stvr]
  -> [MS mthd]
  -> [MS mthd]
  -> CS cls
extraClass inherit' n = RG.intClass n public . inherit'

-- Java, C#, and Swift --

doubleRender :: String
doubleRender = "Double"

double :: (RenderType typ) => VS typ
double = typeFromData Double doubleRender (text doubleRender)

openFileR
  :: (TypeSym typ, IC.AssignStatement stmt var val)
  => (VS val -> VS typ -> VS val)
  -> VS var
  -> VS val
  -> MS stmt
openFileR f vr vl = vr &= f vl infile

openFileW
  :: (IC.AssignStatement stmt var val, TypeSym typ, IC.Literal val typ)
  => (VS val -> VS typ -> VS val -> VS val)
  -> VS var
  -> VS val
  -> MS stmt
openFileW f vr vl = vr &= f vl outfile IC.litFalse

stateVar
  :: forall file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ. (OORenderSym file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => vis -> attch -> VS var -> CS Doc
stateVar s p v = zoom lensCStoMS $ onStateValue (R.stateVar
  (RC.visibility s) (RG.perm p) . RC.statement) (IC.varDec v IC.local)

-- Python and Swift --

self :: (OOTypeSym typ, RenderVariable var typ) => VS var
self = zoom lensVStoMS getClassName >>= (\l -> mkStateVar R.self (obj l)
  R.self')

multiAssign
  :: ( TypeSym typ
     , IC.AssignStatement stmt var val
     , InternalVarElim var
     , RC.RenderValue var val typ
     , RC.RenderVariable var typ
     , RC.ValueElim val
     )
  => (Doc -> Doc) -> [VS var] -> [VS val] -> MS stmt
multiAssign _ [] _ = error "Attempt to write assign statement for no variables."
multiAssign _ _ [] = error "Attempt to write assign statement with no values."
multiAssign f vars vals = if length vals /= 1 && length vars /= length vals
  then error $ "Attempted multiple assign statement with different number " P.<>
    "of variables than values"
  else do
  vrs <- mapM (zoom lensMStoVS) vars
  vls <- mapM (zoom lensMStoVS) vals
  let wrapIfMult :: [a] -> Doc -> Doc
      wrapIfMult l = if length l > 1 then f else id
  mkStateVar "" IC.void (wrapIfMult vrs (variableList vrs)) &=
    mkStateVal IC.void (wrapIfMult vls (valueList vls))

multiReturn
  ::
    ( TypeSym typ
    , IC.ControlStatement bod stmt var val
    , RC.RenderValue var val typ
    , RC.ValueElim val
    )
  => (Doc -> Doc) -> [VS val] -> MS stmt
multiReturn _ [] = error "Attempt to write return statement with no values."
multiReturn _ [v] = returnStmt v
multiReturn f vs = do
  vs' <- mapM (zoom lensMStoVS) vs
  returnStmt $ mkStateVal IC.void $ f $ valueList vs'

listDec
  ::
    ( IC.DeclStatement bod stmt var scope val
    , TypeSym typ
    , IC.Literal val typ
    , VariableElim var typ
    )
  => VS var -> scope -> MS stmt
listDec v scp = listDecDef v scp []

inOutCall
  ::
    ( TypeSym typ
    , RC.InternalAssignStmt stmt var val
    , ValueStatement stmt val
    , IC.VariableValue var val
    )
  => (Label -> VS typ -> [VS val] -> VS val)
  -> Label
  -> [VS val]
  -> [VS var]
  -> [VS var]
  -> MS stmt
inOutCall f n ins [] [] = IC.valStmt $ f n IC.void ins
inOutCall f n ins outs both = RC.multiAssign rets [f n IC.void (fmap IC.valueOf
  both P.<> ins)]
  where rets = both P.<> outs

forLoopError :: String -> String
forLoopError l = "Classic for loops not available in " P.<> l P.<> ", use " P.<>
  "forRange, forEach, or while instead"

mainBody
  :: (RC.BodyElim bod, RC.RenderMethod mthd stmt) => MS bod -> MS mthd
mainBody b = do
  modify setCurrMain
  bod <- b
  modify (setMainDoc $ RC.body bod)
  mthdFromData Pub empty

inOutFunc
  ::
    ( IC.VariableValue var val
    , IC.ParameterSym param var
    , TypeSym typ
    , IC.ScopeSym scope
    , IC.DeclStatement bod stmt var scope val
    , BlockSym block stmt
    , IC.BodySym bod block
    , VariableElim var typ
    , RenderBody bod
    , RenderType typ
    , RC.InternalControlStmt stmt val
    )
  => (VS typ -> [MS param] -> MS bod -> MS mthd)
  -> [VS var]
  -> [VS var]
  -> [VS var]
  -> MS bod
  -> MS mthd
inOutFunc f ins [] [] b = f IC.void (IC.param <$> ins) b
inOutFunc f ins outs both b = f
  (multiType $ onStateValue variableType <$> rets)
  (fmap IC.pointerParam both P.<> fmap IC.param ins)
  (multiBody [bodyStatements $ (`IC.varDec` IC.local) <$> outs, b,
    oneLiner $ RC.multiReturn $ IC.valueOf <$> rets])
  where rets = both P.<> outs

docInOutFunc'
  :: (BlockCommentSym stmt, RenderMethod mthd stmt)
  => FuncDocRenderer
  -> ([VS var] -> [VS var] -> [VS var] -> MS bod -> MS mthd)
  -> String
  -> [(String, VS var)]
  -> [(String, VS var)]
  -> [(String, VS var)]
  -> MS bod -> MS mthd
docInOutFunc' dfr f desc is os bs b = docFuncRepr dfr desc (fst <$> bs P.<> is)
  (fst <$> bs P.<> os) (f (snd <$> is) (snd <$> os) (snd <$> bs) b)

-- Java and Swift --

floatRender :: String
floatRender = "Float"

float :: (RenderType typ) => VS typ
float = typeFromData Float floatRender (text floatRender)

stringRender' :: String
stringRender' = "String"

string' :: (RenderType typ) => VS typ
string' = typeFromData String stringRender' (text stringRender')

-- C# and Swift --

inherit :: Maybe Label -> ParentSpec
inherit n = maybe empty ((colon <+>) . text) n

implements :: [Label] -> ParentSpec
implements is = colon <+> text (intercalate listSep is)

-- | Generates Markdown/DocC style module doc comment.  Useful for Swift, which follows
-- DocC, Julia, which uses Markdown, and any other language that doesn't have
-- Support for a document generator.
modDoc' :: ModuleDocRenderer
modDoc' desc watermark as date m = m : [desc | not (null desc)] P.<>
      [docField authorDoc (stringList as) | not (null as)] P.<>
      [docField dateDoc date | not (null date)] P.<>
      [docField noteDoc watermark]

-- | Creates an arbitrary Markdown/DocC style field for documentation.
-- Takes two strings, one for the field type ('ty'), and another
-- for the field documentation ('info')
docField :: String -> String -> String
docField ty info = docCommandInit P.<> ty P.<> docCommandSep P.<> info

-- | Generates Markdown/DocC style function doc comment.
functionDoc :: FuncDocRenderer
functionDoc desc params returns = [desc | not (null desc)]
  P.<> fmap (\(v, vDesc) -> docCommandInit P.<> paramDoc P.<> " " P.<>
    v P.<> docCommandSep P.<> vDesc) params
  P.<> fmap ((docCommandInit P.<> returnDoc P.<> docCommandSep) ++) returns

docCommandInit, docCommandSep, authorDoc, dateDoc,
  noteDoc, paramDoc, returnDoc :: String
docCommandInit = "- "
docCommandSep = ": "
authorDoc = "Authors"
dateDoc = "Date"
noteDoc = "Note"
paramDoc = "Parameter"
returnDoc = "Returns"

-- | For declaring and optionally defining a variable in a language where
--   declaring a variable before defining it is not required.
--   v is the variable to declare, and e is Nothing if we are not defining it,
--   and (Just d) if d is the value we are defining it as.

fileOpen, fileR, fileW, fileA :: Label
fileOpen = "open"
fileR = "r"
fileW = "w"
fileA = "a"

openFileR', openFileW', openFileA'
  ::
    ( TypeSym typ
    , IC.Literal val typ
    , IC.ValueExpression var val binder typ
    )
  => VS val -> VS val
openFileR' n = funcApp fileOpen infile [n, IC.litString fileR]
openFileW' n = funcApp fileOpen infile [n, IC.litString fileW]
openFileA' n = funcApp fileOpen infile [n, IC.litString fileA]

argExists
  ::
    ( IC.Literal val typ
    , IC.CommandLineArgs val
    , Comparison val
    , IC.List val
    )
  => Integer -> VS val
argExists i = listSize IC.argsList ?> IC.litInt (fromIntegral $ i+1)

-- Python, C#, Swift, and Julia

listSet
  :: ( IC.AssignStatement stmt var val
     , ValueSym val typ
     , IC.IndexTranslator val
     , RC.RenderVariable var typ
     , RC.ValueElim val
     )
  => VS val -> VS val -> VS val -> MS stmt
listSet list idx val = do
  list' <- zoom lensMStoVS list
  idx' <- zoom lensMStoVS (IC.intToIndex idx)
  let listAccessVar = mkVar (render $ RC.value list') (valueType list')
                        (RC.value list' <> brackets (RC.value idx')) -- hack
  listAccessVar &= val

-- Julia and MATLAB --

-- | Convert an integer to an index in a 1-indexed language
--   Since GOOL is 0-indexed, we need to add 1
intToIndex'
  ::
    ( TypeSym typ
    , IC.Literal val typ
    , IC.NumericExpression val
    , RC.RenderValue var val typ
    , RC.ValueElim val
    )
  => VS val -> VS val
intToIndex' v = v `smartAdd` IC.litInt 1

-- | Convert an index to an integer in a 1-indexed language
--   Since GOOL is 0-indexed, we need to subtract 1
indexToInt'
  ::
    ( TypeSym typ
    , IC.Literal val typ
    , IC.NumericExpression val
    , RC.RenderValue var val typ
    , RC.ValueElim val
    )
  => VS val -> VS val
indexToInt' v = v `smartSub` IC.litInt 1
