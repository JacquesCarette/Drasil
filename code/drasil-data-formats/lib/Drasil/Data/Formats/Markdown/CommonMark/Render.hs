-- | Render CommonMark documents with embedded HTML.
module Drasil.Data.Formats.Markdown.CommonMark.Render
  ( EmphasisDelimiter (..),
    CodeFenceStyle (..),
    CommonMarkRenderOptions (..),
    defaultCommonMarkRO,
  )
where

import Drasil.Data.Formats.HTML qualified as HTML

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
        -- Use @<em>@ if Markdown markers could change the result.
        emphasisDelimiter :: EmphasisDelimiter,
        -- | Repeat this delimiter twice for strong emphasis.
        -- Use @<strong>@ when the markers would be ambiguous.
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
