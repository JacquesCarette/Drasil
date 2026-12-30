-- | Implementations defined here are valid in some, but not all, language renderers
module Drasil.Shared.LanguageRenderer.Common (
  boolRender, bool, extVar, funcType, extFuncAppMixedArgs, listAccessFunc,
  varDecDef, listSize
) where

import Prelude hiding (print, pi, (<>))
import Control.Lens.Zoom (zoom)
import Control.Monad.State (modify)
import Text.PrettyPrint.HughesPJ (text, empty)

import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.InterfaceCommon (MixedCall, ValueSym, TypeSym(int),
  VariableElim(variableName), Label, Library, funcApp, getCodeType,
  EmptyStatement, AssignStatement, ValueExpression)
import Drasil.Shared.RendererClassesCommon (call, RenderFunction(funcFromData),
  RenderType(..), RenderVariable, RenderValue, ValueElim)
import Drasil.Shared.LanguageRenderer (access, intValue)
import qualified Drasil.Shared.LanguageRenderer as R (extVar, listAccessFunc)
import Drasil.Shared.LanguageRenderer.Constructors(mkStateVar)
import Drasil.Shared.State (MS, VS, lensMStoVS, useVarName, setVarScope)
import qualified Drasil.Shared.InterfaceCommon as IC
import Drasil.Shared.AST (ScopeData, FuncData)

-- Swift and Julia --

boolRender :: String
boolRender = "Bool"

bool :: (RenderType typ) => VS typ
bool = typeFromData Boolean boolRender (text boolRender)

-- Python, Java, C#, and Julia --

extVar
  :: (RenderVariable var typ)
  => Label -> Label -> VS typ -> VS var
extVar l n t = mkStateVar (l `access` n) t (R.extVar l n)

-- Python, Java, and Julia --

funcType
  :: (IC.TypeElim typ, RenderType typ)
  => [VS typ] -> VS typ -> VS typ
funcType ps' r' =  do
  ps <- sequence ps'
  r <- r'
  typeFromData (Func (getCodeType <$> ps) (getCodeType r)) "" empty

-- Python, Java, C#, Swift, and Julia --
extFuncAppMixedArgs
  :: (RenderValue var val typ)
  => Library -> MixedCall var val typ
extFuncAppMixedArgs l = call (Just l) Nothing

-- Python, C#, Swift, and Julia --

listAccessFunc
  ::
    ( RenderFunction typ
    , IC.TypeElim typ
    , ValueElim val
    , ValueSym val typ
    )
  => VS typ -> VS val -> VS FuncData
listAccessFunc t v = intValue v >>= ((`funcFromData` t) . R.listAccessFunc)

-- Python, Julia, and MATLAB --

varDecDef
  ::
    ( EmptyStatement stmt
    , AssignStatement stmt var val
    , VariableElim var typ
    )
  => (scp -> ScopeData)
  -> VS var
  -> scp
  -> Maybe (VS val)
  -> MS stmt
varDecDef unwrap v scp e = do
  v' <- zoom lensMStoVS v
  modify $ useVarName (variableName v')
  modify $ setVarScope (variableName v') (unwrap scp)
  def e
  where
    def Nothing = IC.emptyStmt
    def (Just d) = IC.assign v d

-- | Call to get the size of a list as a function call
listSize
  :: (TypeSym typ, ValueExpression var val binder typ)
  => String -> VS val -> VS val
listSize fnName list = funcApp fnName int [list]
