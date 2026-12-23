-- | Implementations for C-like renderers are defined here.
module Drasil.Shared.LanguageRenderer.CLike (charRender, float, double, char,
  listType, setType, void, notOp, andOp, orOp, self, litTrue, litFalse, litFloat,
  inlineIf, libFuncAppMixedArgs, libNewObjMixedArgs, listSize, listSize',
  statement, extObjDecNew, for, while, multiAssignError, multiReturnError,
  multiTypeError
) where

import Drasil.FileHandling.Legacy (indent)

import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.InterfaceCommon (Library, TypeElim(..), TypeString(..),
  MixedCall, MixedCtorCall, VariableSym(..), VariableValue(..), VariableElim(..),
  ValueSym(valueType), getCodeType, getTypeString)
import qualified Drasil.Shared.InterfaceCommon as IC
import Drasil.GOOL.InterfaceGOOL (extNewObj, objMethodCallNoParams, ($->))
import qualified Drasil.GOOL.InterfaceGOOL as IG
import Drasil.Shared.RendererClassesCommon (RenderValue(valFromData),
  ValueElim(valuePrec), RenderType(..), InternalTypeElim(..))
import qualified Drasil.Shared.RendererClassesCommon as RC
import Drasil.Shared.Helpers (angles, toState, onStateValue)
import Drasil.Shared.LanguageRenderer (forLabel, whileLabel, containing, getTerm)
import qualified Drasil.Shared.LanguageRenderer as R
import Drasil.Shared.LanguageRenderer.Constructors (mkStateVal, mkStateVar, VSOp,
  unOpPrec, andPrec, orPrec)
import Drasil.Shared.State (MS, VS, lensVStoMS, addLibImportVS,
  getClassName)

import Prelude hiding (break,(<>))
import qualified Prelude as P ((<>))
import Control.Applicative ((<|>))
import Control.Monad.State (modify)
import Control.Lens.Zoom (zoom)
import Text.PrettyPrint.HughesPJ (Doc, text, (<>), (<+>), parens, vcat, semi)
import qualified Text.PrettyPrint.HughesPJ as D

-- Types --

floatRender, doubleRender, charRender, voidRender :: String
floatRender = "float"
doubleRender = "double"
charRender = "char"
voidRender = "void"

float :: (RenderType typ) => VS typ
float = typeFromData Float floatRender (text floatRender)

double :: (RenderType typ) => VS typ
double = typeFromData Double doubleRender (text doubleRender)

char :: (RenderType typ) => VS typ
char = typeFromData Char charRender (text charRender)

listType
  :: (TypeString typ, RenderType typ, TypeElim typ, InternalTypeElim typ)
  => String -> VS typ -> VS typ
listType lst t' = do
  t <- t'
  typeFromData (List (getCodeType t)) (lst
    `containing` getTypeString t) $ text lst <> angles (type' t)

setType
  :: (TypeElim typ, TypeString typ, RenderType typ, InternalTypeElim typ)
  => String -> VS typ -> VS typ
setType lst t' = do
  t <- t'
  typeFromData (Set (getCodeType t)) (lst
    `containing` getTypeString t) $ text lst <> angles (type' t)

void :: (RenderType typ) => VS typ
void = typeFromData Void voidRender (text voidRender)

-- Unary Operators --

notOp :: VSOp
notOp = unOpPrec "!"

-- Binary Operators --

andOp :: VSOp
andOp = andPrec "&&"

orOp :: VSOp
orOp = orPrec "||"
-- Variables --

self :: (IG.OOTypeSym typ, RC.RenderVariable var typ) => VS var
self = do
  l <- zoom lensVStoMS getClassName
  mkStateVar R.this (IG.obj l) R.this'

-- Values --

litTrue :: (RenderValue var val typ, IC.TypeSym typ) => VS val
litTrue = mkStateVal IC.bool (text "true")

litFalse :: (RenderValue var val typ, IC.TypeSym typ) => VS val
litFalse = mkStateVal IC.bool (text "false")

litFloat :: (RenderValue var val typ, IC.TypeSym typ) => Float -> VS val
litFloat f = mkStateVal IC.float (D.float f <> text "f")

inlineIf
  :: (RenderValue var val typ, ValueElim val, ValueSym val typ)
  => VS val -> VS val -> VS val -> VS val
inlineIf c' v1' v2' = do
  c <- c'
  v1 <- v1'
  v2 <- v2'
  valFromData (prec c) Nothing (toState $ valueType v1)
    (RC.value c <+> text "?" <+> RC.value v1 <+> text ":" <+> RC.value v2)
  where prec cd = valuePrec cd <|> Just 0

libFuncAppMixedArgs
  :: (IC.ValueExpression var val binder typ)
  => Library -> MixedCall var val typ
libFuncAppMixedArgs l n t vs ns = modify (addLibImportVS l) >>
  IC.funcAppMixedArgs n t vs ns

libNewObjMixedArgs
  :: (IG.OOValueExpression var val typ)
  => Library -> MixedCtorCall var val typ
libNewObjMixedArgs l tp vs ns = modify (addLibImportVS l) >>
  IG.newObjMixedArgs tp vs ns

-- Functions --

listSize
  :: (IC.TypeSym typ, IG.InternalValueExp var val typ)
  => String -> VS val -> VS val
listSize fnName list = objMethodCallNoParams IC.int list fnName

listSize'
  ::
    ( IC.TypeSym typ
    , VariableSym var typ
    , IG.OOVariableSym var val typ
    , VariableValue var val
    )
  => String -> VS val -> VS val
listSize' lengthName list = valueOf $ list $-> var lengthName IC.int

-- Statements --

statement :: (RC.StatementElim stmt, RC.StatementTerm stmt) => stmt -> Doc
statement st = RC.preStatement st <> getTerm (RC.statementTerm st)

extObjDecNew
  ::
    ( IC.DeclStatement bod stmt var scope val
    , IG.OOValueExpression var val typ
    , VariableElim var typ
    )
  => Library -> VS var -> scope -> [VS val] -> MS stmt
extObjDecNew l v scp vs = IC.varDecDef v scp
  (extNewObj l (onStateValue variableType v) vs)

for :: Doc -> Doc -> Doc -> Doc -> Doc
for initial guard update bod = vcat
  [ forLabel <+> parens (initial <> semi <+> guard <> semi <+> update) <+> R.bodyStart
  , indent bod
  , R.bodyEnd
  ]

while :: (Doc -> Doc) -> Doc -> Doc -> Doc -> Doc -> Doc
while f bStart bEnd val bod = vcat
  [ whileLabel <+> f val <+> bStart
  , indent bod
  , bEnd
  ]

-- Error Messages --

multiAssignError :: String -> String
multiAssignError l = "No multiple assignment statements in " P.<> l

multiReturnError :: String -> String
multiReturnError l = "Cannot return multiple values in " P.<> l

multiTypeError :: String -> String
multiTypeError l = "Multi-types not supported in " P.<> l
