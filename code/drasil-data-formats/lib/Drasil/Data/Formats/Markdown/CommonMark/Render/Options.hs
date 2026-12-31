-- | Rendering options shared by CommonMark blocks and inlines.
module Drasil.Data.Formats.Markdown.CommonMark.Render.Options
  ( EmphasisDelimiter (..),
    CodeFenceStyle (..),
    CommonMarkRenderOptions (..),
    defaultCommonMarkRO,
    CommonMarkDoc,
  )
where

import Control.Monad.Trans.Reader (Reader)
import Drasil.Data.Formats.HTML qualified as HTML
import Prettyprinter (Doc)

-- | Marker used to delimit emphasized CommonMark text.
data EmphasisDelimiter
  = -- | Use an asterisk marker.
    Asterisk
  | -- | Use an underscore marker.
    Underscore
  deriving (Eq, Show)

-- | Marker for fenced code blocks.
data CodeFenceStyle
  = -- | Use backticks.
    BacktickFence
  | -- | Use tildes.
    TildeFence
  deriving (Eq, Show)

-- | Options controlling CommonMark rendering.
data CommonMarkRenderOptions
  = -- | Configure inline delimiters, code fences and embedded HTML rendering.
    CommonMarkRO
      { -- | Preferred Markdown delimiter for emphasis.
        -- The renderer writes @<em>@ instead when the marker
        -- could be misread.
        emphasisDelimiter :: EmphasisDelimiter,
        -- | The renderer doubles this delimiter for strong emphasis and
        -- writes @<strong>@ when the markers could be misread.
        strongDelimiter :: EmphasisDelimiter,
        -- | Fence style for code blocks.
        codeFenceStyle :: CodeFenceStyle,
        -- | Block HTML uses these options unchanged. Inline HTML always
        -- uses 'HTML.InlineLayout' and keeps all other settings.
        htmlRenderOptions :: HTML.HTMLRenderOptions
      }

-- | Default CommonMark rendering options.
--
-- Both emphasis forms use asterisks, code fences use backticks, and HTML
-- uses its default renderer.
defaultCommonMarkRO :: CommonMarkRenderOptions
defaultCommonMarkRO =
  CommonMarkRO
    { emphasisDelimiter = Asterisk,
      strongDelimiter = Asterisk,
      codeFenceStyle = BacktickFence,
      htmlRenderOptions = HTML.defaultHTMLRO
    }

-- | Internal: Each part of the document reads the same rendering options.
type CommonMarkDoc ann = Reader CommonMarkRenderOptions (Doc ann)
