-- | Contains common implementations specific to GOOL
module Drasil.GOOL.LanguageRenderer.CommonGOOL (
  classMethodCall, listAppend, listAdd, innerType
) where

import Drasil.Shared.InterfaceCommon (TypeElim(..), NamedArgs, TypeSym(void),
  IndexTranslator(..), getCodeType, ValueStatement(valStmt))
import Drasil.GOOL.InterfaceGOOL (objMethodCall, convTypeOO, InternalValueExp,
  OOTypeSym)
import Drasil.Shared.RendererClassesCommon (RenderValue(..),
  InternalTypeElim(..))
import Drasil.Shared.LanguageRenderer (dot)
import Drasil.Shared.State (MS, VS)
import Drasil.Shared.Helpers (getInnerType)

classMethodCall
  :: (RenderValue var val typ, InternalTypeElim typ)
  => String
  -> VS typ
  -> VS typ
  -> [VS val]
  -> NamedArgs var val
  -> VS val
classMethodCall f t cls vs ns = do
  c <- cls
  call Nothing (Just $ type' c <> dot) f t vs ns

listAppend
  :: (TypeSym typ, InternalValueExp var val typ, ValueStatement stmt val)
  => String -> VS val -> VS val -> MS stmt
listAppend fnName list val = valStmt $ objMethodCall void list fnName [val]

listAdd
  ::
    ( TypeSym typ
    , IndexTranslator val
    , InternalValueExp var val typ
    , ValueStatement stmt val
    )
  => String -> VS val -> VS val -> VS val -> MS stmt
listAdd fnName list idx val = valStmt $ objMethodCall void list fnName [intToIndex idx, val]

innerType
  :: (TypeElim typ, TypeSym typ, OOTypeSym typ)
  => VS typ -> VS typ
innerType t = t >>= (convTypeOO . getInnerType . getCodeType)
