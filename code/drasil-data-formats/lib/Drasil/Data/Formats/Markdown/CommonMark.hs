-- | Typed CommonMark documents and rendering with structured HTML fallbacks.
--
-- Use the smart constructors to validate each part, then pass the blocks
-- to 'mkCommonMark'. Embedded HTML is accepted without inspection.
--
-- Inline text cannot have whitespace next to 'SoftBreak' or 'HardBreak'.
-- Two emphasis nodes, two strong nodes or two code spans need a separator.
-- A 'SoftBreak' after another break would create a blank line.
-- Empty plain text is ignored when checking these boundaries.
module Drasil.Data.Formats.Markdown.CommonMark
  ( -- * Document model
    CommonMark,
    Block (BlockQuote, OrderedList, UnorderedList, ThematicBreak, HTMLBlock),
    ListItem (..),
    Inline (SoftBreak, HardBreak, HTMLInline),
    HeadingLevel (..),
    URL,
    Source,
    mkPlain,
    mkCodeSpan,
    mkCodeBlock,
    mkEmphasis,
    mkStrong,
    mkLink,
    mkImage,
    mkParagraph,
    mkCommonMark,
    mkHeading,
    -- * Rendering
    renderCommonMark,
    CommonMarkAnnotation,
    layoutCommonMark,
    CommonMarkRenderOptions (..),
    EmphasisDelimiter (..),
    CodeFenceStyle (..),
    defaultCommonMarkRO,
  )
where

import Drasil.Data.Formats.Markdown.CommonMark.Core
import Drasil.Data.Formats.Markdown.CommonMark.Render
  ( CodeFenceStyle (..), CommonMarkRenderOptions (..), EmphasisDelimiter (..),
    CommonMarkAnnotation, defaultCommonMarkRO, layoutCommonMark,
    renderCommonMark )
