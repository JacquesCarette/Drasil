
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
    ( RC.BodyElim bod
    , ParamElim param typ
    , PermElim attch
    , InternalTypeElim typ
    , VisibilityElim vis
    )
  => String
  -> vis
  -> attch
  -> typ
  -> [param]
  -> bod
  -> Doc
renderMethod n s p t ps b = vcat [
  visibility s <+> perm p <+> type' t <+> text n <>
    (parens (parameterList ps) <+> lbrace),
  indent (RC.body b),
  rbrace]

renderListDec
  :: (InternalTypeElim typ, ValueElim val, VariableElim var typ)
  => var -> val -> Doc
renderListDec v n = space <> equals <+> new' <+> type' (variableType v)
  <> parens (value n)

renderConstDecDef
  ::
    ( InternalVarElim var
    , InternalTypeElim typ
    , ValueElim val
    , VariableElim var typ
    )
  => var -> val -> Doc
renderConstDecDef v def = constDec' <+> type' (variableType v) <+>
  variable v <+> equals <+> value def
