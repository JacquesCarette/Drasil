-- | Render CommonMark inline content.
module Drasil.Data.Formats.Markdown.CommonMark.Render.Inline
  ( renderInlines,
  )
where

import Control.Monad.Trans.Reader (asks)
import Data.Char
  ( GeneralCategory (Space), generalCategory, isAlphaNum, isAscii,
    isPunctuation, isSymbol, ord )
import Data.List.NonEmpty qualified as NE
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Drasil.Data.Formats.HTML qualified as HTML
import Drasil.Data.Formats.Markdown.CommonMark.Core
  ( Inline (..), withTextBreaks )
import Drasil.Data.Formats.Markdown.CommonMark.Render.Code (renderCodeSpan)
import Drasil.Data.Formats.Markdown.CommonMark.Render.Options
  ( CommonMarkDoc, EmphasisDelimiter (..), emphasisDelimiter,
    htmlRenderOptions, strongDelimiter )
import Numeric (showHex)
import Prettyprinter (Doc, angles, brackets, enclose, hardline, parens, pretty)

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
