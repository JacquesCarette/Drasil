-- | The structure for a class of renderers is defined here.
module Drasil.Shared.LanguageRenderer (
  -- * Common Syntax
  classDec, dot, commentStart, returnLabel, ifLabel, elseLabel, elseIfLabel,
  forLabel, inLabel, whileLabel, tryLabel, catchLabel, throwLabel, throwsLabel,
  importLabel, blockCmtStart, blockCmtEnd, docCmtStart, bodyStart, bodyEnd,
  endStatement, constDec', exceptionObj', new', this', self', array', listSep',
  argc, argv, args, printLabel, constDec, exceptionObj, mainFunc, new, this,
  self, nullLabel, array, listSep, sqrt, abs, fabs, log10, log, exp, sin, cos,
  tan, asin, acos, atan, floor, ceil, pow, piLabel, access, containing, tuple,
  mathFunc, addExt,

  -- * Default Functions available for use in renderers
  package, file, module', class', multiStmt, block, body, print, printFile,
  param, stateVar, constVar, stateVarList, switch, forEach, assign, addAssign,
  subAssign, increment, decrement, getTerm, return', comment, var, extVar, arg,
  classVarAccess, instanceVarAccess, unOpDocD, unOpDocD', binOpDocD, binOpDocD',
  func, cast, listAccessFunc, objAccess, castObj, break, continue, classLevel,
  instanceLevel, private, public, blockCmt, docCmt, commentedItem, addComments,
  FuncDocRenderer, functionDox, ClassDocRenderer, classDox, ModuleDocRenderer,
  moduleDox, commentedMod, valueList, variableList, binderList, parameterList,
  namedArgList, prependToBody, appendToBody, surroundBody, getterName,
  setterName, intValue
) where

import Drasil.FileHandling.Legacy (blank, indent, indentList)
import Utils.Drasil (capitalize, stringList)

import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.InterfaceCommon (Label, Library, ValueSym(..), TypeElim(..),
  VariableElim(..))
import Drasil.Shared.RendererClassesCommon (ValueElim, StatementElim, BodyElim,
  InternalVarElim, InternalTypeElim(..), InternalBinderElim, ParamElim)
import qualified Drasil.Shared.RendererClassesCommon as RC (BodyElim(..),
  InternalVarElim(..), ValueElim(..), StatementElim(..),
  ParamElim(..), InternalBinderElim(..))
import Drasil.Shared.AST (Terminator(..), FileData(..), fileD, updateFileMod,
  updateMod, TypeData(..), VarData(..), Statement)
import Drasil.Shared.Helpers (hicat, vibcat, vmap, emptyIfEmpty, emptyIfNull)
import Drasil.Shared.State (VS)

import Data.List (intercalate)
import Prelude hiding (break,print,last,sqrt,abs,log,exp,sin,cos,tan,asin,acos,
  atan,floor,mod,(<>))
import qualified Prelude as P ((<>))
import Text.PrettyPrint.HughesPJ (Doc, text, empty, render, (<>), (<+>), ($+$),
  brackets, parens, isEmpty, rbrace, lbrace, vcat, semi, equals, colon, comma)

----------------------------------------
-- Syntax common to several renderers --
----------------------------------------

classDec, dot, commentStart, returnLabel, ifLabel, elseLabel, elseIfLabel,
  forLabel, inLabel, whileLabel, tryLabel, catchLabel, throwLabel, throwsLabel,
  importLabel, blockCmtStart, blockCmtEnd, docCmtStart, bodyStart, bodyEnd,
  endStatement, constDec', exceptionObj', new', this', self', array',
  listSep' :: Doc
classDec = text "class"
dot = text "."
commentStart = text "//"
returnLabel = text "return"
ifLabel = text "if"
elseLabel = text "else"
elseIfLabel = elseLabel <+> ifLabel
forLabel = text "for"
inLabel = text "in"
whileLabel = text "while"
tryLabel = text "try"
catchLabel = text "catch"
throwLabel = text "throw"
throwsLabel = text "throws"
importLabel = text "import"
blockCmtStart = text "/*"
blockCmtEnd = text "*/"
docCmtStart = text "/**"
bodyStart = lbrace
bodyEnd = rbrace
endStatement = semi
constDec' = text constDec
exceptionObj' = text exceptionObj
new' = text new
this' = text this
self' = text self
array' = text array
listSep' = text listSep

argc, argv, args, printLabel, constDec, exceptionObj, mainFunc, new, this,
  self, nullLabel, array, listSep :: String
argc = "argc"
argv = "argv"
args = "args"
printLabel = "print"
constDec = "const"
exceptionObj = "Exception"
mainFunc = "main"
new = "new"
this = "this"
self = "self"
nullLabel = "null"
array = "[]"
listSep = ", "

sqrt, abs, fabs, log10, log, exp, sin, cos, tan, asin, acos, atan, floor,
  ceil, pow, piLabel :: String
sqrt = "sqrt"
abs = "abs"
fabs = "fabs"
log10 = "log10"
log = "log"
exp = "exp"
sin = "sin"
cos = "cos"
tan = "tan"
asin = "asin"
acos = "acos"
atan = "atan"
floor = "floor"
ceil = "ceil"
pow = "pow"
piLabel = "pi"

access :: String -> String -> String
access q n = q P.<> "." P.<> n

containing :: String -> String -> String
containing l e = l P.<> "<" P.<> e P.<> ">"

tuple :: [String] -> String
tuple ts = "(" P.<> intercalate listSep ts P.<> ")"

mathFunc :: String -> String
mathFunc = access "Math"

addExt :: String -> String -> String
addExt ext nm = nm P.<> "." P.<> ext

----------------------------------
-- Functions for rendering code --
----------------------------------

package :: Label -> Doc -> FileData -> FileData
package n end f = fileD (n P.<> "/" P.<> filePath f) (updateMod
  (\d -> emptyIfEmpty d (vibcat [text "package" <+> text n <> end, d]))
  (fileMod f))

file :: Doc -> Doc -> Doc -> Doc
file t m b = vibcat [
  t,
  m,
  b]

-- Many function names in this module conflict with names of functions that are
-- part of GOOL's interface. This module is thus intended to be imported
-- qualified.

-----------------------------------------------
-- 'Default' functions used in the renderers --
-----------------------------------------------

-- Module --

module' :: Doc -> Doc -> Doc -> Doc
module' ls fs cs = emptyIfEmpty (fs <> cs) (vibcat (filter (not . isEmpty)
  [ls, fs, cs]))

-- Class --

class' :: Label -> Doc -> Doc -> Doc -> Doc -> Doc
class' n p s vs fs = vcat [
  s <+> classDec <+> text n <+> p <+> lbrace,
  indentList [
    vs,
    blank,
    fs],
  rbrace]

-- Groupings --

multiStmt :: [Statement] -> Statement
multiStmt sts = (vcat (fmap statement statements), Empty)
  where statements = filter notNullStatement sts
        notNullStatement s = not (isEmpty (fst s))

block :: [Doc] -> Doc
block sts = vcat $ filter (not . isEmpty) sts

body :: [Doc] -> Doc
body bs = vibcat $ filter (not . isEmpty) bs

-- IO --

print :: (ValueElim r val) => r val -> r val -> Doc
print printFn v = RC.value printFn <> parens (RC.value v)

printFile :: Label -> Doc -> Doc
printFile fn f = f <> dot <> text fn

-- Parameters --

param
  :: (InternalTypeElim r typ, VariableElim r var typ, InternalVarElim r var)
  => r var -> Doc
param v = type' (variableType v) <+> RC.variable v

-- StateVar --

stateVar :: Doc -> Doc -> Doc -> Doc
stateVar s p dec = s <+> p <+> dec

constVar :: Doc -> Doc -> Doc -> VarData -> Doc
constVar s end p v = s <+> p <+> constDec' <+> typeDoc (varType v) <+>
  varDoc v <> end

stateVarList :: [Doc] -> Doc
stateVarList = vcat

-- Controls --

switch
  :: (BodyElim r bod, StatementElim r stmt, ValueElim r val)
  => (Doc -> Doc)
  -> r stmt
  -> r val
  -> r bod
  -> [(r val, r bod)]
  -> Doc
switch f st v defBody cs =
  let caseDoc (l, result) = vcat [
        text "case" <+> RC.value l <> colon,
        indentList [
          RC.body result,
          RC.statement st]]
      defaultSection = vcat [
        text "default" <> colon,
        indentList [
          RC.body defBody,
          RC.statement st]]
  in vcat [
      text "switch" <> f (RC.value v) <+> lbrace,
      indentList [
        vmap caseDoc cs,
        defaultSection],
      rbrace]

forEach :: Doc -> Doc -> Doc -> Doc -> Doc -> Doc -> Doc
forEach forEachLabel inLbl vTp vr iterator bod = vcat
  [ forEachLabel <+> parens (vTp <+> vr <+> inLbl <+> iterator) <+> bodyStart
  , indent bod
  , bodyEnd
  ]

-- Statements --

assign
  :: (InternalVarElim r var, ValueElim r val)
  => r var -> r val -> Doc
assign vr vl = RC.variable vr <+> equals <+> RC.value vl

addAssign :: (InternalVarElim r var, ValueElim r val) => r var -> r val -> Doc
addAssign vr vl = RC.variable vr <+> text "+=" <+> RC.value vl

subAssign :: (InternalVarElim r var, ValueElim r val) => r var -> r val -> Doc
subAssign vr vl = RC.variable vr <+> text "-=" <+> RC.value vl

increment :: (InternalVarElim r var) => r var -> Doc
increment v = RC.variable v <> text "++"

decrement :: (InternalVarElim r var) => r var -> Doc
decrement v = RC.variable v <> text "--"

return' :: (ValueElim r val) => [r val] -> Doc
return' vs = returnLabel <+> valueList vs

comment :: Label -> Doc -> Doc
comment cmt cStart = cStart <+> text cmt

statement :: Statement -> Doc
statement (s, t) = s <> getTerm t

getTerm :: Terminator -> Doc
getTerm Semi = semi
getTerm Empty = empty

-- Value Printers --

var :: Label -> Doc
var = text

extVar :: Library -> Label -> Doc
extVar l n = text l <> dot <> text n

arg :: (ValueElim r val) => r val -> r val -> Doc
arg n argsList = RC.value argsList <> brackets (RC.value n)

classVarAccess :: Doc -> Doc -> Doc
classVarAccess c v = c <> dot <> v

instanceVarAccess :: Doc -> Doc ->  Doc
instanceVarAccess n1 n2 = n1 <> dot <> n2

unOpDocD :: Doc -> Doc -> Doc
unOpDocD op v = op <> parens v

unOpDocD' :: Doc -> Doc -> Doc
unOpDocD' op v = op <> v

binOpDocD :: Doc -> Doc -> Doc -> Doc
binOpDocD op v1 v2 = v1 <+> op <+> v2

binOpDocD' :: Doc -> Doc -> Doc -> Doc
binOpDocD' op v1 v2 = op <> parens (v1 <> comma <+> v2)

-- Functions --

func :: Doc -> Doc
func fnApp = dot <> fnApp

cast :: Doc -> Doc
cast = parens

listAccessFunc :: (ValueElim r val) => r val -> Doc
listAccessFunc v = brackets $ RC.value v

objAccess :: Doc -> Doc -> Doc
objAccess v f = v <> f

castObj :: Doc -> Doc -> Doc
castObj t v = t <> parens v

-- Attachment --

classLevel :: Doc
classLevel = text "static"

instanceLevel :: Doc
instanceLevel = empty

-- Jumps --

break :: Doc
break = text "break"

continue :: Doc
continue = text "continue"

-- Visibility --

private :: Doc
private = text "private"

public :: Doc
public = text "public"

-- Comment Functions --

blockCmt :: [String] -> Doc -> Doc -> Doc
blockCmt lns start end = start <+> vcat (text <$> lns) <+> end

docCmt :: [String] -> Doc -> Doc -> Doc
docCmt lns start end = emptyIfNull lns $
  vcat $ start : fmap (indent . text) lns P.<> [end]

commentedItem :: Doc -> Doc -> Doc
commentedItem cmt itm = emptyIfEmpty itm cmt $+$ itm

commentLength :: Int
commentLength = 75

endCommentLabel :: Label
endCommentLabel = "End"

addComments :: Label -> Doc -> Doc -> Doc
addComments c cStart b = vcat [
  commentDelimit c cStart,
  b,
  endCommentDelimit c cStart]

commentDelimit :: Label -> Doc -> Doc
commentDelimit c cStart =
  let com = cStart <> text (" " P.<> c P.<> " ")
  in com <> text (dashes (render com) commentLength)

endCommentDelimit :: Label -> Doc -> Doc
endCommentDelimit c = commentDelimit (endCommentLabel P.<> " " P.<> c)

dashes :: String -> Int -> String
dashes s l = replicate (l - length s) '-'

type FuncDocRenderer = String -> [(String, String)] -> [String] -> [String]

functionDox :: FuncDocRenderer
functionDox desc params returns = [doxBrief P.<> desc | not (null desc)]
  P.<> fmap (\(v, vDesc) -> doxParam P.<> v P.<> " " P.<> vDesc) params
  P.<> fmap (doxReturn ++) returns

type ClassDocRenderer = String -> [String]

classDox :: ClassDocRenderer
classDox desc = [doxBrief P.<> desc | not (null desc)]

type ModuleDocRenderer = String -> String -> [String] -> String -> String -> [String]

moduleDox :: ModuleDocRenderer
moduleDox desc watermark as date m = (doxFile P.<> m) :
  [doxAuthor P.<> stringList as | not (null as)] P.<>
  [doxDate P.<> date | not (null date)] P.<>
  [doxBrief P.<> desc | not (null desc)] P.<>
  [doxNote P.<> watermark]

commentedMod :: (StatementElim r stmt) => FileData -> r stmt -> FileData
commentedMod m cmt = updateFileMod (updateMod (commentedItem $ RC.statement cmt $+$ blank) (fileMod m)) m

-- Helper Functions --

valueList :: (ValueElim r val) => [r val] -> Doc
valueList = hicat listSep' . fmap RC.value

variableList :: (InternalVarElim r var) => [r var] -> Doc
variableList = hicat listSep' . fmap RC.variable

binderList :: (InternalBinderElim r binder) => [r binder] -> Doc
binderList = hicat listSep' . fmap RC.binderElim

parameterList :: (ParamElim r param typ) => [r param] -> Doc
parameterList = hicat listSep' . fmap RC.parameter

namedArgList
  :: (InternalVarElim r var, ValueElim r val)
  => Doc -> [(r var, r val)] -> Doc
namedArgList sep = hicat listSep' . fmap (\(vr,vl) -> RC.variable vr <> sep
  <> RC.value vl)

prependToBody :: Statement -> Doc -> Doc
prependToBody s b = vcat [statement s, maybeBlank, b]
  where maybeBlank = emptyIfEmpty (fst s) (emptyIfEmpty b blank)

appendToBody :: Doc -> Statement -> Doc
appendToBody b s = vcat [b, maybeBlank, statement s]
  where maybeBlank = emptyIfEmpty b (emptyIfEmpty (fst s) blank)

surroundBody :: Statement -> Doc -> Statement -> Doc
surroundBody p b a = prependToBody p (appendToBody b a)

getterName :: String -> String
getterName s = "get" P.<> capitalize s

setterName :: String -> String
setterName s = "set" P.<> capitalize s

intValue :: (TypeElim r typ, ValueSym r val typ) => VS (r val) -> VS (r val)
intValue i = i >>= intValue' . getCodeType . valueType
  where intValue' Integer = i
        intValue' _ = error "Value passed to intValue must be Integer"

doxCommand, doxBrief, doxParam, doxReturn, doxFile, doxAuthor, doxDate, doxNote :: String
doxCommand = "\\"
doxBrief = doxCommand P.<> "brief "
doxParam = doxCommand P.<> "param "
doxReturn = doxCommand P.<> "return "
doxFile = doxCommand  P.<> "file "
doxAuthor = doxCommand P.<> "author "
doxDate = doxCommand P.<> "date "
doxNote = doxCommand P.<> "note "
