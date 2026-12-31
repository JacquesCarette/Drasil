
-- | Contains renderer-related functions specific to GOOL

module Drasil.GOOL.Renderers (
  renderMethod, renderListDec, renderConstDecDef
) where

import Drasil.FileHandling.Legacy (indent)

import Drasil.Shared.InterfaceCommon (VariableElim(..))
import Drasil.Shared.RendererClassesCommon (InternalVarElim(..),
  VisibilityElim(..), InternalTypeElim(..), ValueElim(..), ParamElim)
import qualified Drasil.Shared.RendererClassesCommon as RC (BodyElim(..))
import Drasil.GOOL.RendererClassesOO (PermElim(..))
import Drasil.Shared.LanguageRenderer (parameterList, new', constDec')

import Prelude hiding ((<>))
import Text.PrettyPrint.HughesPJ (Doc, (<+>), (<>), vcat, text, lbrace, rbrace,
  parens, space, equals)

renderMethod
  ::
    ( RC.BodyElim r bod
    , ParamElim r param typ
    , PermElim r attch
    , InternalTypeElim r typ
    , VisibilityElim r vis
    )
  => String
  -> r vis
  -> r attch
  -> r typ
  -> [r param]
  -> r bod
  -> Doc
renderMethod n s p t ps b = vcat [
  visibility s <+> perm p <+> type' t <+> text n <>
    (parens (parameterList ps) <+> lbrace),
  indent (RC.body b),
  rbrace]

renderListDec
  :: (InternalTypeElim r typ, ValueElim r val, VariableElim r var typ)
  => r var -> r val -> Doc
renderListDec v n = space <> equals <+> new' <+> type' (variableType v)
  <> parens (value n)

renderConstDecDef
  ::
    ( InternalVarElim r var
    , InternalTypeElim r typ
    , ValueElim r val
    , VariableElim r var typ
    )
  => r var -> r val -> Doc
renderConstDecDef v def = constDec' <+> type' (variableType v) <+>
  variable v <+> equals <+> value def
