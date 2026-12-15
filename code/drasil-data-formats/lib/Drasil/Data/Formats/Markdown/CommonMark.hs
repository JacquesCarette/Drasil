-- | Typed CommonMark documents.
--
-- Use the smart constructors to validate each part, then pass the blocks
-- to 'mkCommonMark'. Embedded HTML is accepted without inspection.
module Drasil.Data.Formats.Markdown.CommonMark
  ( -- * Document model
    CommonMark,
    Block (BlockQuote, CodeBlock, OrderedList, UnorderedList, ThematicBreak, HTMLBlock),
    ListItem (..),
    Inline (Emphasis, Strong, CodeSpan, Link, Image, SoftBreak, HardBreak, HTMLInline),
    HeadingLevel (..),
    URL,
    Source,
    mkPlain,
    mkParagraph,
    mkCommonMark,
    mkHeading,
  )
where

import Drasil.Data.Formats.Markdown.CommonMark.Core
