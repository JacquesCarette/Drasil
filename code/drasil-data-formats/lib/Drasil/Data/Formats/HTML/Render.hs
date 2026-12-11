{-# LANGUAGE OverloadedStrings #-}

module Drasil.Data.Formats.HTML.Render
  ( renderHTML,
    renderHTMLFragment,
    HTMLRenderOptions (..),
    HTMLLayout (..),
    ElementLayout (..),
    defaultElementLayouts,
    defaultHTMLRO,
  )
where

import Control.Monad.Trans.Reader (Reader, asks, runReader)
import Data.Map qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Drasil.Data.Formats.Commons (hardVcat, prettyContent)
import Drasil.Data.Formats.HTML.Core
  ( Attr (..),
    Cell (..),
    CustomTag (..),
    DItem (..),
    Format (..),
    HeadingLevel (..),
    HTML (..),
    HTMLBody (..),
    HTMLHead (..),
    LItem (..),
    ListType (..),
    Row (..),
    TagType (..),
  )
import Prettyprinter
  ( Doc,
    angles,
    dquotes,
    equals,
    group,
    hardline,
    hcat,
    hsep,
    indent,
    line',
    nest,
    pretty,
    space,
    vcat,
  )

-- | Layout within HTML elements and body fragments.
data HTMLLayout
  = VerticalLayout
    -- ^ Lay out elements according to their tag names.
    Int
    -- ^ The number of spaces to use for each level of indentation.
    (M.Map Text ElementLayout)
    -- ^ Per-tag layouts; missing tags use 'OwnLines'.
  | InlineLayout
    -- ^ Add no layout whitespace within elements or between fragment nodes.
    -- Preserve whitespace already present in the content.
    -- A @script@ body still goes on its own lines.

-- | Where vertical layout puts an element's children.
data ElementLayout
  = SameLine
    -- ^ Concatenate the opening tag, children and closing tag without breaks.
  | OwnLines
    -- ^ Always on indented lines between the tags, with hard breaks.
  | SameLineIfFits
    -- ^ On the same line as the tags when the whole element fits within
    -- the available page width; otherwise as 'OwnLines'.

-- | Default per-tag layouts; unlisted tags use 'OwnLines'.
defaultElementLayouts :: M.Map Text ElementLayout
defaultElementLayouts = M.fromList $
  [(tag, SameLine) | tag <-
    [ "li", "dt", "th", "td", "figcaption", "b", "em", "sub", "sup",
      "span", "a", "h1", "h2", "h3", "h4", "h5", "h6"
    ]] <> [("p", OwnLines), ("dd", OwnLines)]

data HTMLRenderOptions = HTMLRO
  { -- | What 'TagType' is each 'CustomTag'?
    customElementTagTypes :: M.Map CustomTag TagType,
    -- | Layout used throughout the document or fragment.
    htmlLayout :: HTMLLayout
  }

-- | Default 'HTMLRenderOptions' with standard indentation and no custom tags.
defaultHTMLRO :: HTMLRenderOptions
defaultHTMLRO = HTMLRO M.empty (VerticalLayout 2 defaultElementLayouts)

-- | Internal: A 'Doc' built by reading the 'HTMLRenderOptions'.
type HTMLDoc ann = Reader HTMLRenderOptions (Doc ann)

-- | Render 'HTML' to a 'Doc'.
-- The doctype is followed by a newline in both layouts.
renderHTML :: HTMLRenderOptions -> HTML -> Doc ann
renderHTML opt htmlTree = runReader renderDocument opt
  where
    HTML heads bodies = normalizeHTML htmlTree
    renderDocument = do
      headDoc <- renderHeadSec heads
      bodyDoc <- renderBodySec bodies
      html <- wrapBlock "html" [] [headDoc, bodyDoc]
      pure $ vcat ["<!DOCTYPE html>", html]

-- | Render body nodes without the doctype, @html@, @head@ or @body@ wrappers.
-- Adjacent text nodes are merged first, as in 'renderHTML'.
renderHTMLFragment :: HTMLRenderOptions -> [HTMLBody] -> Doc ann
renderHTMLFragment opt bodies =
  runReader (renderFragment (normalizeBody bodies)) opt

-- | Internal: Render already-normalized body nodes using the selected layout.
renderFragment :: [HTMLBody] -> HTMLDoc ann
renderFragment bodies = do
  docs <- traverse renderBody bodies
  layout <- asks htmlLayout
  pure $ case layout of
    VerticalLayout _ _ -> vcat docs
    InlineLayout -> hcat docs

-- | Internal: Render the 'head' section
renderHeadSec :: [HTMLHead] -> HTMLDoc ann
renderHeadSec heads = do
  headDocs <- traverse renderHead heads
  wrapBlock "head" [] headDocs

-- | Internal: Render the 'body' section
renderBodySec :: [HTMLBody] -> HTMLDoc ann
renderBodySec bodies = do
  contents <- renderFragment bodies
  wrapBlock "body" [] [contents | not (null bodies)]

-- | Internal: Render 'head' elements
renderHead :: HTMLHead -> HTMLDoc ann
renderHead (Link relation file attrs) =
  pure $ angles ("link" <> renderAttrs (Attr "rel" relation : Attr "href" file : attrs))
renderHead (Title txt) = pure $ wrapLine "title" [] [pretty (escapeHTMLText txt)]
renderHead (Meta attrs) = pure $ angles ("meta" <> renderAttrs attrs)
renderHead (Script attrs txt) = do
  layout <- asks htmlLayout
  case layout of
    VerticalLayout _ _ -> wrapBlock "script" attrs body
    InlineLayout -> pure $ vcat $
      [angles ("script" <> renderAttrs attrs)] <> body <> ["</script>"]
  where
    body = [pretty txt | not (T.null txt)]

-- | Internal: Render 'body' elements
renderBody :: HTMLBody -> HTMLDoc ann
renderBody (Div attrs ch) = renderElement "div" attrs ch
renderBody (Paragraph attrs ch) = renderElement "p" attrs ch
renderBody (List Unordered attrs items) = do
  itemDocs <- traverse renderIList items
  wrapBlock "ul" attrs itemDocs
  where
    renderIList (LItem iAttrs ch) = renderElement "li" iAttrs ch
renderBody (List Ordered attrs items) = do
  itemDocs <- traverse renderIList items
  wrapBlock "ol" attrs itemDocs
  where
    renderIList (LItem iAttrs ch) = renderElement "li" iAttrs ch
renderBody (Section attrs ch) = renderElement "section" attrs ch
renderBody (DescriptionList attrs items) = do
  itemDocs <- traverse renderDItem items
  wrapBlock "dl" attrs itemDocs
  where
    renderDItem (DTerm iAttrs ch) = renderElement "dt" iAttrs ch
    renderDItem (DDetails iAttrs ch) = renderElement "dd" iAttrs ch
renderBody (Table attrs rows) = do
  rowDocs <- traverse renderRow rows
  wrapBlock "table" attrs rowDocs
  where
    renderRow (Row rAttrs cells) = do
      cellDocs <- traverse renderCell cells
      wrapBlock "tr" rAttrs cellDocs
    renderCell (THeader cAttrs ch) = renderElement "th" cAttrs ch
    renderCell (TData cAttrs ch) = renderElement "td" cAttrs ch
renderBody (Figure attrs ch) = renderElement "figure" attrs ch
renderBody (FigCaption attrs ch) = renderElement "figcaption" attrs ch
renderBody (TextFormat fmt attrs ch) = renderElement (fmtTag fmt) attrs ch
renderBody (Heading lvl attrs ch) = renderElement (headTag lvl) attrs ch
renderBody (Anchor url attrs ch) =
  renderElement "a" (Attr "href" url : attrs) ch
renderBody (Img source altTxt attrs) =
  pure $ angles ("img" <> renderAttrs (Attr "src" source : Attr "alt" altTxt : attrs))
renderBody (RawText txt) = pure $ prettyContent (escapeHTMLText txt)
renderBody (Custom (CT tagName) attrs ch) = do
  tagTypes <- asks customElementTagTypes
  case M.lookup (CT tagName) tagTypes of
    Just Void -> pure $ angles (pretty tagName <> renderAttrs attrs <> " /")
    _ -> renderElement tagName attrs ch
renderBody (Comment cmmnt) = pure $ "<!-- " <> prettyContent cmmnt <> " -->"

-- | Internal: gets tag from text format
fmtTag :: Format -> Text
fmtTag Bold = "b"
fmtTag Emphasis = "em"
fmtTag Subscript = "sub"
fmtTag Superscript = "sup"
fmtTag Span = "span"

-- | Internal: gets tag from heading level
headTag :: HeadingLevel -> Text
headTag H1 = "h1"
headTag H2 = "h2"
headTag H3 = "h3"
headTag H4 = "h4"
headTag H5 = "h5"
headTag H6 = "h6"

-- | Internal: Render an element using its configured per-tag layout.
renderElement :: Text -> [Attr] -> [HTMLBody] -> HTMLDoc ann
renderElement tag attrs [] = pure $ wrapLine tag attrs []
renderElement tag attrs ch = do
  docs <- traverse renderBody ch
  layout <- asks htmlLayout
  let opening = angles (pretty tag <> renderAttrs attrs)
      closing = angles ("/" <> pretty tag)
      contents br = joinChildren br (zip ch docs)
  pure $ case layout of
    InlineLayout -> wrapLine tag attrs docs
    VerticalLayout indentation layouts ->
      case M.findWithDefault OwnLines tag layouts of
        SameLine -> wrapLine tag attrs docs
        OwnLines -> hardVcat
          [opening, indent indentation (contents hardline), closing]
        SameLineIfFits -> group $
          opening <> nest indentation (line' <> contents line')
            <> line' <> closing
  where
    joinChildren br ((node, doc) : rest@((next, _) : _)) =
      doc <> (if isBlock node || isBlock next then br else mempty)
        <> joinChildren br rest
    joinChildren _ nodes = hcat (snd <$> nodes)

-- | Internal: Whether a body node requires breaks between neighbouring nodes.
isBlock :: HTMLBody -> Bool
isBlock (RawText _) = False
isBlock TextFormat{} = False
isBlock Anchor{} = False
isBlock Img{} = False
isBlock _ = True

-- | Internal: In vertical layout, indent children on separate lines
-- between the opening and closing tags.
-- Empty elements keep their opening and closing tags together.
-- Hard breaks prevent enclosing groups from flattening nested blocks.
wrapBlock :: Text -> [Attr] -> [Doc ann] -> HTMLDoc ann
wrapBlock tag attrs [] = pure $ wrapLine tag attrs []
wrapBlock tag attrs docs = do
  layout <- asks htmlLayout
  case layout of
    InlineLayout -> pure $ wrapLine tag attrs docs
    VerticalLayout indentation _ ->
      pure $ hardVcat
        [ angles (pretty tag <> renderAttrs attrs),
          indent indentation (vcat docs),
          angles ("/" <> pretty tag)
        ]

-- | Internal: Wrap an element with tag and its children in the same line
wrapLine :: Text -> [Attr] -> [Doc ann] -> Doc ann
wrapLine tag attrs docs =
  angles (pretty tag <> renderAttrs attrs) <> hcat docs <> angles ("/" <> pretty tag)

-- | Internal: Render attribute in the format 'key="value"'
renderAttrs :: [Attr] -> Doc ann
renderAttrs [] = mempty
renderAttrs attrs = space <> hsep (rAttr <$> attrs)
  where
    rAttr (Attr k v) = pretty k <> rValue v
    rValue value =
      case value of
        "" -> mempty
        _ -> equals <> dquotes (pretty value)

-- | Internal: Escapes a character for encoding in HTML
escapeHTMLText :: Text -> Text
escapeHTMLText = T.concatMap escapeChar
  where
    escapeChar '<'  = "&lt;"
    escapeChar '>'  = "&gt;"
    escapeChar '&'  = "&amp;"
    escapeChar '"'  = "&quot;"
    escapeChar '\'' = "&#39;"
    escapeChar c    = T.singleton c

-- | Internal: Normalizes the whole HTML tree at once
normalizeHTML :: HTML -> HTML
normalizeHTML (HTML heads bodies) = HTML heads (normalizeBody bodies)

-- | Internal: Normalizes body elements, merging adjacent 'RawText'
normalizeBody :: [HTMLBody] -> [HTMLBody]
normalizeBody [] = []
normalizeBody (RawText a : RawText b : rest) = normalizeBody (RawText (a <> b) : rest)
normalizeBody (x : xs) = normalizeNode x : normalizeBody xs

-- | Internal: Normalizes children from each node
normalizeNode :: HTMLBody -> HTMLBody
normalizeNode (Div attrs ch) = Div attrs (normalizeBody ch)
normalizeNode (Paragraph attrs ch) = Paragraph attrs (normalizeBody ch)
normalizeNode (List t attrs items) = List t attrs (normItem <$> items)
  where
    normItem (LItem a ch) = LItem a (normalizeBody ch)
normalizeNode (DescriptionList attrs items) = DescriptionList attrs (normDItem <$> items)
  where
    normDItem (DTerm a ch) = DTerm a (normalizeBody ch)
    normDItem (DDetails a ch) = DDetails a (normalizeBody ch)
normalizeNode (Table attrs rows) = Table attrs (normRow <$> rows)
  where
    normRow (Row a cells) = Row a (normCell <$> cells)
    normCell (THeader a ch) = THeader a (normalizeBody ch)
    normCell (TData a ch) = TData a (normalizeBody ch)
normalizeNode (Figure attrs ch) = Figure attrs (normalizeBody ch)
normalizeNode (FigCaption attrs ch) = FigCaption attrs (normalizeBody ch)
normalizeNode (TextFormat fmt attrs ch) = TextFormat fmt attrs (normalizeBody ch)
normalizeNode (Heading lvl attrs ch) = Heading lvl attrs (normalizeBody ch)
normalizeNode (Anchor url attrs ch) = Anchor url attrs (normalizeBody ch)
normalizeNode (Custom ct attrs ch) = Custom ct attrs (normalizeBody ch)
normalizeNode node = node
