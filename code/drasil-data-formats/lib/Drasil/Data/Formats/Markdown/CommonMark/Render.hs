{-# LANGUAGE OverloadedStrings #-}

-- | Render CommonMark documents with embedded HTML.
module Drasil.Data.Formats.Markdown.CommonMark.Render
  ( EmphasisDelimiter (..),
    CodeFenceStyle (..),
    CommonMarkRenderOptions (..),
    defaultCommonMarkRO,
    renderCommonMark,
    CommonMarkAnnotation,
    layoutCommonMark,
  )
where

import Control.Monad (zipWithM)
import Control.Monad.Trans.Reader (asks, runReader)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Drasil.Data.Formats.HTML qualified as HTML
import Drasil.Data.Formats.Markdown.CommonMark.Core
  ( Block (..), CommonMark (..), HeadingLevel, Inline (..), ListItem (..) )
import Drasil.Data.Formats.Markdown.CommonMark.Render.Code (renderCodeFence)
import Drasil.Data.Formats.Markdown.CommonMark.Render.Inline (renderInlines)
import Drasil.Data.Formats.Markdown.CommonMark.Render.Layout
  ( CommonMarkAnnotation (..), layoutCommonMark )
import Drasil.Data.Formats.Markdown.CommonMark.Render.Options
  ( CodeFenceStyle (..), CommonMarkDoc, CommonMarkRenderOptions (..),
    EmphasisDelimiter (..), defaultCommonMarkRO )
import Prettyprinter
  ( Doc, align, annotate, column, concatWith, hardline, pretty,
    surround, (<+>) )

-- | Render a document without a trailing newline. Line endings in plain text
-- count as 'SoftBreak' nodes.
--
-- Keep blank lines out of HTML text and all line breaks out of inline HTML.
-- A paragraph must not begin with an HTML comment or consist of a lone tag.
-- CommonMark may read such a paragraph as a raw HTML block.
-- Empty HTML prints nothing, so do not use it to separate two nodes or as
-- the only content of a list item.
--
-- Turn the result into text with 'layoutCommonMark'. Renderers that ignore
-- annotations omit block quote markers.
renderCommonMark :: CommonMarkRenderOptions -- ^ Rendering options.
                 -> CommonMark -- ^ Document to render.
                 -> Doc CommonMarkAnnotation
renderCommonMark opt (CommonMark blocks) = runReader (renderBlocks blocks) opt

-- | Internal: Omit empty HTML before deciding which blocks are neighbours.
renderBlocks :: [Block] -> CommonMarkDoc CommonMarkAnnotation
renderBlocks blocks = renderSequence (mapMaybe visibleBlock blocks)

-- | Internal: A fragment such as @*x*@ needs a block tag to prevent emphasis.
-- An empty fragment contributes no blank lines.
visibleBlock :: Block -> Maybe Block
visibleBlock (HTMLBlock bodies) = case filter nonemptyHTML bodies of
  [] -> Nothing
  nodes@(first : _)
    | startsHTMLBlock first -> Just (HTMLBlock nodes)
    | otherwise -> Just (HTMLBlock [HTML.Div [] nodes])
visibleBlock block = Just block

-- | Internal: Separate consecutive blocks with a blank line.
renderSequence :: [Block] -> CommonMarkDoc CommonMarkAnnotation
renderSequence [] = pure mempty
renderSequence [block] = renderBlock block
renderSequence (block : remaining@(next : _)) = do
  here <- renderBlock block
  rest <- renderSequence remaining
  let separator = blockSeparator block next
  pure (surround separator here rest)

-- | Internal: Without a comment, @- a@ and @- b@ form a single list even
-- with a blank line between them.
blockSeparator :: Block -> Block -> Doc ann
blockSeparator OrderedList{} OrderedList{} = listSeparator
blockSeparator UnorderedList{} UnorderedList{} = listSeparator
blockSeparator _ _ = blankLine

-- | Internal: Keep the comment on its own between the two lists.
listSeparator :: Doc ann
listSeparator = surround "<!-- -->" blankLine blankLine

-- | Internal: A paragraph boundary must survive @group@.
blankLine :: Doc ann
blankLine = hardline <> hardline

-- | Internal: Render a single block without surrounding blank lines.
renderBlock :: Block -> CommonMarkDoc CommonMarkAnnotation
renderBlock (Heading level contents) = renderHeading level contents
renderBlock (Paragraph contents) = renderInlines contents
renderBlock (BlockQuote blocks) = renderQuote blocks
renderBlock (CodeBlock info contents) = renderCodeFence info contents
renderBlock (OrderedList items) = renderList markers items
  where
    markers = [pretty n <> "." | n <- [1 :: Int ..]]
renderBlock (UnorderedList items) = renderList (repeat "-") items
-- @- ---@ loses the list, whereas @- ***@ puts the break inside the item.
renderBlock ThematicBreak = pure "***"
renderBlock (HTMLBlock bodies) = do
  options <- asks htmlRenderOptions
  pure (HTML.renderHTMLFragment options bodies)

-- | Internal: An empty heading needs only its hashes, for example @##@.
renderHeading :: HeadingLevel -> [Inline] -> CommonMarkDoc ann
renderHeading level contents
  | any hasContent contents = (hashes <+>) <$> renderInlines contents
  | otherwise = pure hashes
  where
    count = fromEnum level + 1
    hashes = pretty (T.replicate count "#")
    hasContent (HTMLInline body) = nonemptyHTML body
    hasContent _ = True

-- | Internal: Only an empty 'HTML.RawText' node counts as empty.
nonemptyHTML :: HTML.HTMLBody -> Bool
nonemptyHTML (HTML.RawText text) = not (T.null text)
nonemptyHTML _ = True

-- | Internal: These tags start raw HTML blocks until the next blank line.
-- Inline tags, comments and custom tags need a wrapper for following text.
startsHTMLBlock :: HTML.HTMLBody -> Bool
startsHTMLBlock (HTML.Div _ _) = True
startsHTMLBlock (HTML.Paragraph _ _) = True
startsHTMLBlock HTML.Heading{} = True
startsHTMLBlock HTML.List{} = True
startsHTMLBlock (HTML.Section _ _) = True
startsHTMLBlock (HTML.Table _ _) = True
startsHTMLBlock (HTML.DescriptionList _ _) = True
startsHTMLBlock (HTML.Figure _ _) = True
startsHTMLBlock (HTML.FigCaption _ _) = True
startsHTMLBlock _ = False

-- | Internal: Align later lines with the item body, even after @10. @.
renderList :: [Doc CommonMarkAnnotation] -> NonEmpty ListItem
           -> CommonMarkDoc CommonMarkAnnotation
renderList markers items = do
  bodies <- zipWithM renderItem markers (toList items)
  pure (concatWith (surround blankLine) bodies)
  where
    renderItem marker (ListItem blocks) = do
      body <- renderBlocks (toList blocks)
      pure (marker <+> align body)

-- | Internal: Record the column before adding any quote markers. In @- > a@
-- the quote starts in column two. Nested quotes can share a column.
renderQuote :: [Block] -> CommonMarkDoc CommonMarkAnnotation
renderQuote blocks = do
  body <- renderBlocks blocks
  let mark start = annotate (QuoteAt start) body
  pure (column mark)
