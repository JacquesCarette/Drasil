-- | A typed document model for the supported CommonMark subset.
module Drasil.Data.Formats.Markdown.CommonMark.Core
  ( -- * CommonMark document
    CommonMark(..),
    Block(..),
    ListItem(..),
    Inline(..),
    HeadingLevel(..),
    URL,
    Source,
    -- * Smart constructors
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
    -- * Internal
    withTextBreaks,
  )
where

import Data.Char (isSpace)
import Data.List (intersperse)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as T
import Drasil.Data.Formats.HTML.Core (HeadingLevel(..))
import Drasil.Data.Formats.HTML.Core qualified as HTML

-- | A complete CommonMark document.
newtype CommonMark
  = -- | Construct a document from top-level blocks.
    CommonMark
      [Block] -- ^ Top-level blocks in source order.
  deriving (Eq, Show)

-- | A block-level CommonMark node.
data Block
  = -- | A heading. Use 'mkHeading' to validate its contents.
    Heading
      HeadingLevel -- ^ Heading level.
      [Inline] -- ^ Heading contents.
  | -- | A paragraph. Use 'mkParagraph' to validate its contents.
    Paragraph
      [Inline] -- ^ Paragraph contents.
  | -- | A block quote.
    BlockQuote
      [Block] -- ^ Quoted block contents.
  | -- | A fenced code block. Use 'mkCodeBlock' to validate its info string.
    CodeBlock
      (Maybe Text) -- ^ Optional info string; its first word usually
                   --   names the code language.
      Text -- ^ Literal code contents.
  | -- | An ordered list.
    OrderedList
      (NonEmpty ListItem) -- ^ Items in source order.
  | -- | An unordered list.
    UnorderedList
      (NonEmpty ListItem) -- ^ Items in source order.
  | -- | A thematic break.
    ThematicBreak
  | -- | Structured HTML rendered as a block fallback.
    HTMLBlock
      [HTML.HTMLBody] -- ^ HTML body nodes in source order.
  deriving (Eq, Show)

-- | A list item contains at least one block.
newtype ListItem
  = -- | Group blocks under one list marker.
    ListItem
      (NonEmpty Block) -- ^ Blocks in source order.
  deriving (Eq, Show)

-- | An inline CommonMark node.
data Inline
  = -- | Nonempty plain text. Use 'mkPlain' to validate it.
    Plain
      Text -- ^ Text to escape when rendered; a line ending is a soft break.
  | -- | Emphasized contents. Use 'mkEmphasis' to validate them.
    Emphasis
      [Inline] -- ^ Inline contents to emphasize.
  | -- | Strongly emphasized contents. Use 'mkStrong' to validate them.
    Strong
      [Inline] -- ^ Inline contents to strongly emphasize.
  | -- | Inline code. Use 'mkCodeSpan' to validate its contents.
    CodeSpan
      Text -- ^ Literal code contents.
  | -- | A hyperlink. Use 'mkLink' to validate its destination and label.
    Link
      URL -- ^ Link destination.
      [Inline] -- ^ Link label.
  | -- | An image. Use 'mkImage' to validate its source and description.
    Image
      Source -- ^ Image source.
      Text -- ^ Plain image description, without formatting.
  | -- | A source newline that may render as a space.
    SoftBreak
  | -- | A forced line break.
    HardBreak
  | -- | Structured HTML rendered as an inline fallback.
    HTMLInline
      HTML.HTMLBody -- ^ HTML body node placed inline.
  deriving (Eq, Show)

-- | Create nonempty plain text. A line ending inside the text counts as
-- a 'SoftBreak', so the rules about breaks apply to it as well.
mkPlain :: Text -- ^ Nonempty text.
        -> Either String Inline
mkPlain text
  | T.null text = Left "Plain text cannot be empty."
  | otherwise = Right (Plain text)

-- | Markdown has no empty code span and turns line endings into spaces.
mkCodeSpan :: Text -- ^ Nonempty single-line code.
           -> Either String Inline
mkCodeSpan text
  | T.null text = Left "Code spans require nonempty text."
  | not (isSingleLine text) =
      Left "Code spans cannot contain CR or LF."
  | otherwise = Right (CodeSpan text)

-- | A backtick or line ending in the info string can invalidate the fence.
mkCodeBlock :: Maybe Text -- ^ Optional single-line info without backticks.
            -> Text -- ^ Literal code, which may be empty or multiline.
            -> Either String Block
mkCodeBlock info text
  | any (T.any (== '`')) info =
      Left "Code block info strings cannot contain backticks."
  | not (all isSingleLine info) =
      Left "Code block info strings cannot contain CR or LF."
  | otherwise = Right (CodeBlock info text)

-- | Create emphasis. A break at either end prevents the markers from
-- delimiting the text.
mkEmphasis :: [Inline] -- ^ Contents may be empty or include interior breaks.
           -> Either String Inline
mkEmphasis contents
  | hasEdgeBreak contents =
      Left "Emphasis cannot start or end with a line break."
  | otherwise = Emphasis <$> checkInlines contents

-- | Create strong emphasis with the same boundary rules as 'mkEmphasis'.
mkStrong :: [Inline] -- ^ Contents may be empty or include interior breaks.
         -> Either String Inline
mkStrong contents
  | hasEdgeBreak contents =
      Left "Strong emphasis cannot start or end with a line break."
  | otherwise = Strong <$> checkInlines contents

hasEdgeBreak :: [Inline] -> Bool
hasEdgeBreak contents = case withTextBreaks contents of
  [] -> False
  first : rest -> isBreak first || endsWithBreak rest

isBreak :: Inline -> Bool
isBreak SoftBreak = True
isBreak HardBreak = True
isBreak _ = False

endsWithBreak :: [Inline] -> Bool
endsWithBreak [] = False
endsWithBreak [node] = isBreak node
endsWithBreak (_ : rest) = endsWithBreak rest

-- | Create a Markdown link. A nested Markdown link would cause the
-- outer link to be lost, even inside emphasis or strong emphasis.
mkLink :: URL -- ^ Single-line destination.
       -> [Inline] -- ^ Label without nested Markdown links.
       -> Either String Inline
mkLink url contents
  | not (isSingleLine url) =
      Left "Link destinations cannot contain CR or LF."
  | any containsLink contents = Left "Link labels cannot contain links."
  | otherwise = Link url <$> checkInlines contents

containsLink :: Inline -> Bool
containsLink (Link _ _) = True
containsLink (Emphasis contents) = any containsLink contents
containsLink (Strong contents) = any containsLink contents
containsLink _ = False

-- | Image descriptions become plain alt text, so formatting is not accepted.
mkImage :: Source -- ^ Single-line image source.
        -> Text -- ^ Single-line description.
        -> Either String Inline
mkImage source description
  | not (isSingleLine source) =
      Left "Image sources cannot contain CR or LF."
  | not (isSingleLine description) =
      Left "Image descriptions cannot contain CR or LF."
  | otherwise = Right (Image source description)

-- | Create a nonempty paragraph. Leading whitespace can start a code
-- block, and a trailing hard break would print a literal backslash.
-- A paragraph containing only whitespace can end a list item early.
mkParagraph :: [Inline] -- ^ No leading whitespace or trailing break.
            -> Either String Block
mkParagraph contents
  | all isOnlyWhitespace nodes =
      Left "Paragraphs cannot contain only whitespace."
  | endsWithBreak nodes =
      Left "Paragraphs cannot end with a line break."
  | first : _ <- nodes, startsWithSpace first =
      Left "Paragraphs cannot start with whitespace."
  -- A blank first line can turn nested list markers into a thematic break.
  | SoftBreak : _ <- nodes =
      Left "Paragraphs cannot start with a soft break."
  | otherwise = Paragraph <$> checkInlines contents
  where
    nodes = withTextBreaks contents
    isOnlyWhitespace (Plain text) = T.all isSpace text
    isOnlyWhitespace _ = False

-- | Show each line ending inside plain text as a 'SoftBreak', so one
-- set of rules covers both ways to write a break.
withTextBreaks :: [Inline] -> [Inline]
withTextBreaks = concatMap splitPlain
  where
    splitPlain (Plain text) = filter (/= Plain T.empty) $
      intersperse SoftBreak (Plain <$> T.split (== '\n') (lfOnly text))
    splitPlain node = [node]
    -- CRLF is one line ending, and so is a CR alone.
    lfOnly = T.map crToLf . T.replace (T.pack "\r\n") (T.pack "\n")
    crToLf '\r' = '\n'
    crToLf char = char

startsWithSpace :: Inline -> Bool
startsWithSpace (Plain text) | Just (char, _) <- T.uncons text = isSpace char
startsWithSpace _ = False

endsWithSpace :: Inline -> Bool
endsWithSpace (Plain text) | Just (_, char) <- T.unsnoc text = isSpace char
endsWithSpace _ = False

-- | Reject neighbouring nodes that Markdown would read differently.
-- This only checks; valid contents are returned unchanged.
-- Printed side by side, two emphases read as one (@*a**b*@), and two
-- spaces before a soft break read as a hard break.
checkInlines :: [Inline] -- ^ Inline contents in source order.
             -> Either String [Inline]
checkInlines contents
  | any isRepeatedDelimiter neighbours =
      Left "Adjacent emphasis or code spans of the same kind need a separator."
  | any isBlankLine neighbours =
      Left "Inline contents cannot contain blank lines."
  | any isSpaceByBreak neighbours =
      Left "Inline contents cannot have whitespace next to a line break."
  | otherwise = Right contents
  where
    nodes = withTextBreaks contents
    neighbours = zip nodes (drop 1 nodes)

    isRepeatedDelimiter (Emphasis _, Emphasis _) = True
    isRepeatedDelimiter (Strong _, Strong _) = True
    isRepeatedDelimiter (CodeSpan _, CodeSpan _) = True
    isRepeatedDelimiter _ = False

    isBlankLine (before, SoftBreak) = isBreak before
    isBlankLine _ = False

    isSpaceByBreak (before, after) =
      (isBreak before && startsWithSpace after) ||
      (endsWithSpace before && isBreak after)

-- | Build a document from blocks validated at construction.
mkCommonMark :: [Block] -- ^ Top-level blocks in source order.
             -> CommonMark
mkCommonMark = CommonMark

-- | Reject line breaks even inside formatting or link labels.
-- Embedded HTML is accepted without inspection.
mkHeading :: HeadingLevel -- ^ Heading level.
          -> [Inline] -- ^ Single-line heading contents.
          -> Either String Block
mkHeading level contents
  | all isSingleLine contents = Heading level <$> checkInlines contents
  | otherwise = Left "Headings require inline content without line breaks."

-- | Values that can fit on one line of a CommonMark heading.
class SingleLine a where
  -- | Check for CR, LF and break nodes without inspecting HTML.
  isSingleLine :: a -> Bool

instance SingleLine Inline where
  isSingleLine SoftBreak = False
  isSingleLine HardBreak = False
  isSingleLine (Emphasis contents) = all isSingleLine contents
  isSingleLine (Strong contents) = all isSingleLine contents
  isSingleLine (Link _ label) = all isSingleLine label
  isSingleLine (Plain text) = isSingleLine text
  -- Smart constructors check text fields. Embedded HTML is unrestricted.
  isSingleLine _ = True

instance SingleLine Text where
  isSingleLine = not . T.any (`elem` ['\r', '\n'])

-- | Destination of a link.
type URL = Text

-- | Source of an image.
type Source = Text
