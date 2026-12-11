-- | Typed CommonMark documents.
--
-- Build a document with 'mkCommonMark' and its parts with the other smart
-- constructors. Each one returns an error for invalid input.
module Drasil.Data.Formats.Markdown.CommonMark
  ( -- * Document model
    CommonMark,
    Block (Paragraph, BlockQuote, CodeBlock, OrderedList, UnorderedList, ThematicBreak, HTMLBlock),
    ListItem (..),
    Inline (..),
    HeadingLevel (..),
    URL,
    Source,
    mkCommonMark,
    mkHeading,
  )
where

import Drasil.Data.Formats.Markdown.CommonMark.Core
