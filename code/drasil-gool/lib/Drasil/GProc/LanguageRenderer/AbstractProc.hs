

module Drasil.GProc.LanguageRenderer.AbstractProc (fileDoc, fileFromData,
  buildModule, docMod, modFromData, innerType, arrayElem, listAppend,
  listAdd, function
) where

import Drasil.Shared.InterfaceCommon (Label,
   TypeSym, funcApp, getCodeType, convType, ValueStatement(..),
   ValueExpression, IndexTranslator)
import qualified Drasil.Shared.InterfaceCommon as IC
import qualified Drasil.Shared.RendererClassesCommon as RC
import qualified Drasil.GProc.RendererClassesProc as RP
import Drasil.Shared.AST (isSource)
import Drasil.Shared.Helpers (vibcat, toState, emptyIfEmpty, getInnerType,
  onStateValue)
import Drasil.Shared.LanguageRenderer (addExt)
import qualified Drasil.Shared.LanguageRenderer.CommonPseudoOO as CP (modDoc')
import Drasil.Shared.LanguageRenderer.Constructors (mkStateVar)
import Drasil.Shared.State (MS, VS, FS, lensFStoGS, lensFStoMS,
  getModuleName, setModuleName, setMainMod, currFileType, currMain, addFile)

import Prelude hiding ((<>))
import qualified Prelude as P ((<>))
import Control.Monad.State (modify)
import Control.Lens ((^.), over)
import Control.Lens.Zoom (zoom)
import Text.PrettyPrint.HughesPJ (Doc, isEmpty, brackets, (<>), render)

-- Files --

fileDoc :: (RP.RenderFile file mod stmt) => String -> FS mod -> FS file
fileDoc ext md = do
  m <- md
  nm <- getModuleName
  let fp = addExt ext nm
  RP.fileFromData fp (toState m)

fileFromData
  :: (RP.ModuleElim mod)
  => (FilePath -> mod -> file) -> FilePath -> FS mod -> FS file
fileFromData f fpath mdl' = do
  -- Add this file to list of files as long as it is not empty
  mdl <- mdl'
  modify (\s -> if isEmpty (RP.module' mdl)
    then s
    else over lensFStoGS (addFile (s ^. currFileType) fpath) $
      -- If this is the main source file, set it as the main module in the state
      if s ^. currMain && isSource (s ^. currFileType)
        then over lensFStoGS (setMainMod fpath) s
        else s)
  pure $ f fpath mdl

-- Parameters: Module name, Doc for imports, Doc to put at bottom of module,
-- methods
buildModule
  :: (RC.MethodElim mthd, RP.RenderMod mod)
  => Label -> FS Doc -> FS Doc -> [MS mthd] -> FS mod
buildModule n imps bot fs = RP.modFromData n (do
  fns <- mapM (zoom lensFStoMS) fs
  is <- imps
  bt <- bot
  let fnDocs = vibcat (fmap RC.method fns P.<> [bt])
  pure $ emptyIfEmpty fnDocs (vibcat (filter (not . isEmpty) [is, fnDocs])))

docMod
  :: (RC.BlockCommentSym stmt, RP.RenderFile file mod stmt)
  => String -> String -> String -> [String] -> String -> FS file -> FS file
docMod e d wm a dt fl = RP.commentedMod fl
  (RC.docComment $ CP.modDoc' d wm a dt . addExt e <$> getModuleName)

modFromData :: Label -> (Doc -> mod) -> FS Doc -> FS mod
modFromData n f d = modify (setModuleName n) >> onStateValue f d

-- Lists and Arrays --

innerType :: (TypeSym typ, IC.TypeElim typ) => VS typ -> VS typ
innerType t = t >>= (convType . getInnerType . getCodeType)

-- | Call to append a value to a list using a function call
listAppend
  ::
    ( TypeSym typ
    , ValueStatement stmt val
    , ValueExpression var val binder typ
    )
  => String -> VS val -> VS val -> MS stmt
listAppend fnName list val = valStmt $
  funcApp fnName IC.void [list, val]

-- | Call to insert a value into a list as a function call
listAdd
  ::
    ( TypeSym typ
    , IndexTranslator val
    , ValueStatement stmt val
    , ValueExpression var val binder typ
    )
  => String -> VS val -> VS val -> VS val -> MS stmt
listAdd fnName list idx val = valStmt $
  funcApp fnName IC.void [list, IC.intToIndex idx, val]

arrayElem
  ::
    ( TypeSym typ
    , IC.ValueSym val typ
    , IndexTranslator val
    , RC.RenderVariable var typ
    , IC.TypeElim typ
    , RC.ValueElim val
    )
  => VS val -> VS val -> VS var
arrayElem arr' i' = do
  i <- IC.intToIndex i'
  arr <- arr'
  let vName = render $ RC.value arr
      vType = innerType $ pure $ IC.valueType arr
      vRender = RC.value arr <> brackets (RC.value i)
  mkStateVar vName vType vRender

function
  :: (RC.MethodTypeSym typ, RP.ProcRenderMethod mthd vis param bod typ)
  => Label
  -> vis
  -> VS typ
  -> [MS param]
  -> MS bod
  -> MS mthd
function n s t = RP.intFunc False n s (RC.mType t)
