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
import Control.Monad.Trans.Reader (Reader, asks, runReader)
import Data.Char
  ( GeneralCategory (Space), generalCategory, isAlphaNum, isAscii,
    isPunctuation, isSymbol, ord )
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Builder qualified as Builder
import Drasil.Data.Formats.HTML qualified as HTML
import Drasil.Data.Formats.Markdown.CommonMark.Core
  ( Block (..), CommonMark (..), HeadingLevel, Inline (..), ListItem (..),
    withTextBreaks )
import Numeric (showHex)
import Prettyprinter
  ( Doc, SimpleDocStream (..), align, angles, annotate, brackets, column,
    concatWith, defaultLayoutOptions, enclose, hardline, layoutPretty, parens,
    pretty, surround, (<+>) )
import Text.Regex.TDFA (Regex, makeRegex, matchTest)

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

-- | Layout information used by 'layoutCommonMark'.
newtype CommonMarkAnnotation
  = -- | Mark the beginning of a block quote.
    QuoteAt Int -- ^ Column measured before inserting quote markers.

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

-- | Internal: Each part of the document reads the same rendering options.
type CommonMarkDoc ann = Reader CommonMarkRenderOptions (Doc ann)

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

-- | Lay out a document at the default page width, including quote markers.
layoutCommonMark :: Doc CommonMarkAnnotation -- ^ Document to lay out.
                 -> Text
layoutCommonMark document = TL.toStrict text
  where
    stream = layoutPretty defaultLayoutOptions document
    output = writeStream [] stream
    text = Builder.toLazyText output

-- | Internal: Keep open quote columns innermost first. The first line gets
-- its marker when the quote opens. Subsequent lines use the same column.
writeStream :: [Int] -> SimpleDocStream CommonMarkAnnotation -> Builder.Builder
writeStream _ SFail = error "CommonMark layout failed"
writeStream _ SEmpty = mempty
writeStream open (SChar c rest) = Builder.singleton c <> writeStream open rest
writeStream open (SText _ text rest) =
  Builder.fromText text <> writeStream open rest
writeStream open (SLine indent rest) =
  let prefix = quoteIndent open indent
      start = "\n" <> lineStart prefix rest
  in Builder.fromText start <> writeStream open rest
writeStream open (SAnnPush (QuoteAt start) rest) =
  let marker = lineStart "> " rest
  in Builder.fromText marker <> writeStream (start : open) rest
writeStream open (SAnnPop rest) = writeStream (drop 1 open) rest

-- | Internal: An empty quote or a blank quoted line needs just @>@.
lineStart :: Text -> SimpleDocStream ann -> Text
lineStart prefix SAnnPop{} = T.stripEnd prefix
lineStart prefix SLine{} = T.stripEnd prefix
lineStart prefix _ = prefix

-- | Internal: Insert each marker at its original column. For @> - a@ the
-- list's two spaces come after the marker. For @- > a@ they come before.
-- On blank lines prettyprinter may report zero indentation. The marker
-- stays at its column and 'T.replicate' adds no spaces after it.
quoteIndent :: [Int] -> Int -> Text
quoteIndent [] indent = T.replicate indent " "
quoteIndent (start : outer) indent =
  let before = quoteIndent outer start
      after = T.replicate (indent - start) " "
      marked = before <> "> "
  in marked <> after

-- | Internal: Print each line ending in plain text as a soft break.
-- Pass every node its neighbours for the underscore check.
renderInlines :: [Inline] -> CommonMarkDoc ann
renderInlines = go Nothing . withTextBreaks
  where
    go _ [] = pure mempty
    go previous (node : remaining) = do
      here <- renderInline previous node (listToMaybe remaining)
      rest <- go (Just node) remaining
      pure (here <> rest)

-- | Internal: Only emphasis needs to inspect its neighbours.
renderInline :: Maybe Inline -> Inline -> Maybe Inline -> CommonMarkDoc ann
renderInline before node after = case node of
  Plain text -> pure (pretty (escapePlain text))
  Emphasis xs -> format emphasisDelimiter id "em" xs
  Strong xs -> format strongDelimiter twice "strong" xs
  CodeSpan text -> renderCodeSpan text
  Link url contents -> do
    label <- renderInlines contents
    pure (link label url)
  Image source description -> do
    let escaped = escapePlain description
        label = pretty escaped
    pure ("!" <> link label source)
  SoftBreak -> pure hardline
  HardBreak -> pure ("\\" <> hardline)
  HTMLInline body -> renderInlineHTML body
  where
    twice marker = marker <> marker

    format select repeatMarker tag xs = do
      delimiter <- asks select
      body <- renderInlines xs
      let marker = repeatMarker (delimiterDoc delimiter)
      pure $ if usesMarkers node xs delimiter before after
        then enclose marker marker body
        else enclose (angles tag) (angles ("/" <> tag)) body

-- | Internal: Links and images share the same destination syntax.
link :: Doc ann -> Text -> Doc ann
link label destination = brackets label <> parens target
  where
    escaped = escapeDestination destination
    target = angles (pretty escaped)

-- | Internal: Use HTML when an edge is not alphanumeric plain text
-- or when inner markers of the same kind could pair with outer ones.
usesMarkers :: Inline -> [Inline] -> EmphasisDelimiter
  -> Maybe Inline -> Maybe Inline -> Bool
usesMarkers node contents delimiter before after
  | not (wordEdges contents) = False
  | any (containsSameKind node) contents = False
  | delimiter == Asterisk = True
  | otherwise = boundary lastChar before && boundary firstChar after

-- | Internal: Only the first and last nodes touch the markers.
wordEdges :: [Inline] -> Bool
wordEdges contents = case NE.nonEmpty contents of
  Nothing -> False
  Just xs -> startsWord (NE.head xs) && endsWord (NE.last xs)
  where
    startsWord = any isAlphaNum . firstChar
    endsWord = any isAlphaNum . lastChar

-- | Internal: Underscores need word boundaries since @x_a_@ stays literal.
boundary :: (Inline -> Maybe Char) -> Maybe Inline -> Bool
boundary _ Nothing = True
boundary touching (Just node) = any underscoreBoundary (touching node)

-- | Internal: A combining mark in @की_a_@ keeps the underscores literal.
-- Only CommonMark whitespace and punctuation separate words here. A symbol
-- counts only in ASCII, because parsers disagree on @€_a_@.
underscoreBoundary :: Char -> Bool
underscoreBoundary c
  | generalCategory c == Space = True
  | c `elem` ['\t', '\f'] = True
  | isPunctuation c = True
  | otherwise = isAscii c && isSymbol c

-- | Internal: Only plain text supplies a character at a marker's edge.
firstChar, lastChar :: Inline -> Maybe Char
firstChar (Plain text) = fst <$> T.uncons text
firstChar _ = Nothing
lastChar (Plain text) = snd <$> T.unsnoc text
lastChar _ = Nothing

-- | Internal: Same-kind emphasis can also occur inside a link label.
containsSameKind :: Inline -> Inline -> Bool
containsSameKind Emphasis{} Emphasis{} = True
containsSameKind Strong{} Strong{} = True
containsSameKind outer (Emphasis nodes) = any (containsSameKind outer) nodes
containsSameKind outer (Strong nodes) = any (containsSameKind outer) nodes
containsSameKind outer (Link _ nodes) = any (containsSameKind outer) nodes
containsSameKind _ _ = False

-- | Internal: Render a single emphasis marker.
delimiterDoc :: EmphasisDelimiter -> Doc ann
delimiterDoc Asterisk = "*"
delimiterDoc Underscore = "_"

-- | Internal: Escape ASCII punctuation so @1. x@ prints as @1\\. x@
-- and stays a paragraph instead of starting a numbered list.
escapePlain :: Text -> Text
escapePlain = T.concatMap escapePlainChar

-- | Internal: ASCII symbols such as @$@ also admit a backslash escape.
escapePlainChar :: Char -> Text
escapePlainChar c
  | needsEscape = "\\" <> T.singleton c
  | otherwise = T.singleton c
  where
    punctuation = isPunctuation c || isSymbol c
    needsEscape = isAscii c && punctuation

-- | Internal: Keep spaces and delimiters inside a link or image destination.
-- For example, @/a b@ becomes @</a%20b>@. Preserve existing percent escapes.
escapeDestination :: Text -> Text
escapeDestination = T.concatMap escapeChar
  where
    escapeChar '&' = "&amp;"
    escapeChar c
      | needsEncoding c = percentEncode c
      | otherwise = T.singleton c

    needsEncoding c
      | c <= ' ' || c == '\DEL' = True
      | otherwise = c `elem` ['<', '>', '\\', '"']

-- | Internal: Write one ASCII byte as two hexadecimal digits.
-- For example, a tab becomes @%09@.
percentEncode :: Char -> Text
percentEncode c = "%" <> T.justifyRight 2 '0' digits
  where
    hex = showHex (ord c) ""
    digits = T.toUpper (T.pack hex)

-- | Internal: Inline HTML uses the caller's settings with inline layout.
renderInlineHTML :: HTML.HTMLBody -> CommonMarkDoc ann
renderInlineHTML body = do
  options <- asks htmlRenderOptions
  let inline = options {HTML.htmlLayout = HTML.InlineLayout}
  pure (HTML.renderHTMLFragment inline [protectText body])

-- | Internal: Inline tags still allow Markdown. Escape @*x*@ inside a span
-- to prevent emphasis, leaving HTML entities to the HTML renderer.
protectText :: HTML.HTMLBody -> HTML.HTMLBody
protectText (HTML.RawText text) = HTML.RawText (T.concatMap escapeChar text)
  where
    escapeChar c
      | T.elem c "<>&\"'" = T.singleton c
      | otherwise = escapePlainChar c
protectText (HTML.TextFormat fmt attrs nodes) =
  HTML.TextFormat fmt attrs (protectText <$> nodes)
protectText (HTML.Anchor url attrs nodes) =
  HTML.Anchor url attrs (protectText <$> nodes)
protectText (HTML.Custom tag attrs nodes) =
  HTML.Custom tag attrs (protectText <$> nodes)
protectText node = node

-- | Internal: Use one backtick for @x@ and at least three for @a`b@.
renderCodeSpan :: Text -> CommonMarkDoc ann
renderCodeSpan contents = pure (enclose marker marker body)
  where
    marker
      | T.any (== '`') contents = pretty (fenceText '`' contents)
      | otherwise = "`"
    body
      | needsCodeSpanPadding contents = enclose " " " " (pretty contents)
      | otherwise = pretty contents

-- | Internal: Pad boundary backticks to separate them from the delimiters.
-- Also pad @" x "@ because CommonMark strips one space from each end
-- unless the entire span consists of spaces.
needsCodeSpanPadding :: Text -> Bool
needsCodeSpanPadding = matchTest codeSpanPaddingRegex

codeSpanPaddingRegex :: Regex
codeSpanPaddingRegex = makeRegex ("^`|`$|^ .*[^ ].* $" :: Text)

-- | Internal: Print the code one line at a time, so list indentation and
-- quote markers reach every line. 'T.lines' consumes the last newline if
-- present, so @x@ and @x\n@ have one line and @x\n\n@ has two.
renderCodeFence :: Maybe Text -> Text -> CommonMarkDoc ann
renderCodeFence info input = do
  style <- asks codeFenceStyle
  let marker = fenceChar style
      contents = normalizeLineEndings input
      fence = pretty (fenceText marker contents)
      suffix = foldMap (fenceInfo marker) info
      opening = fence <> suffix
      code = pretty <$> T.lines contents
      linesOfCode = opening : code <> [fence]
  pure (hardVcat linesOfCode)

-- | Internal: Use the caller's fence style for every block.
fenceChar :: CodeFenceStyle -> Char
fenceChar BacktickFence = '`'
fenceChar TildeFence = '~'

-- | Internal: A leading tilde would extend a tilde fence, so write @~~~ ~hs@.
-- Double backslashes and escape ampersands to keep @&copy;@ literal.
fenceInfo :: Char -> Text -> Doc ann
fenceInfo marker info
  | T.singleton marker `T.isPrefixOf` info = " " <> pretty escaped
  | otherwise = pretty escaped
  where
    literalSlashes = T.replace "\\" "\\\\" info
    escaped = T.replace "&" "&amp;" literalSlashes

-- | Internal: CRLF and a lone CR each count as one line ending.
normalizeLineEndings :: Text -> Text
normalizeLineEndings = T.replace "\r" "\n" . T.replace "\r\n" "\n"

-- | Internal: A code line cannot be flattened, even inside @group@.
hardVcat :: [Doc ann] -> Doc ann
hardVcat = concatWith (surround hardline)

-- | Internal: A fence must be longer than any run in the code. A line of
-- three backticks, for example, would close a three-backtick fence.
fenceText :: Char -> Text -> Text
fenceText marker contents = T.replicate fenceLength (T.singleton marker)
  where
    runs = T.split (/= marker) contents
    longestRun = maximum (0 : fmap T.length runs)
    fenceLength = max 3 (longestRun + 1)
