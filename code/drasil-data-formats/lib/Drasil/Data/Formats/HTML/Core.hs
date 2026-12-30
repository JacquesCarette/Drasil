{-# LANGUAGE OverloadedStrings #-}

module Drasil.Data.Formats.HTML.Core
  ( -- * HTML
    -- ** AST
    HTML(..), HTMLBody(..), HTMLHead(..), TagType(..), CustomTag(..), Attr(..),
    Format(..), HeadingLevel(..), Row(..), Cell(..), LItem(..), DItem(..), ListType(..),
    -- * Smart Constructors
    attr, id_, class_, rawText, rawText', customTag, htmlComment, htmlAnchor,
    bold, bold_, emphasis, emphasis_, subscript, subscript_, superscript, superscript_,
    h1, h2, h3, h4, h5, h6,
    span, span_, toHLevel, figureImage,
    htmlScript, inlineScript, externalScript, stylesheet
  )
where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.String (IsString(..))
import Data.Text (Text)
import qualified Data.Text as T
import Prelude hiding (span)

-- | HTML Attrs for tags in the format key="value".
-- Use 'attr' to validate the attribute name.
data Attr = Attr
  Text -- ^ Key
  Text -- ^ Value
  deriving (Show, Eq)

-- | An HTML document with a head and a body.
data HTML = HTML [HTMLHead] [HTMLBody]
  deriving (Show, Eq)

-- | Head elements
data HTMLHead
  = Script [Attr] Text -- ^ A script. 'htmlScript' checks its text.
  | Title Text -- ^ The document title.
  | Meta [Attr] -- ^ Document metadata supplied as attributes.
  | -- | A link to an external resource.
    Link
      Relation -- ^ Relationship to the document, such as @stylesheet@.
      File -- ^ Resource location.
      [Attr]
  deriving (Show, Eq)

-- | Body elements
data HTMLBody
  = Div [Attr] [HTMLBody] -- ^ A container for related content.
  | Paragraph [Attr] [HTMLBody] -- ^ A paragraph of text and inline elements.
  | TextFormat Format [Attr] [HTMLBody] -- ^ Formatted inline content.
  | Heading HeadingLevel [Attr] [HTMLBody] -- ^ A heading at the given level.
  | List ListType [Attr] [LItem] -- ^ An ordered or unordered list.
  | Section [Attr] [HTMLBody] -- ^ A section of the document.
  | Table [Attr] [Row] -- ^ A table of rows.
  | DescriptionList [Attr] [DItem] -- ^ Terms and their descriptions.
  | Anchor URL [Attr] [HTMLBody] -- ^ A link. 'htmlAnchor' checks its contents.
  | Figure [Attr] [HTMLBody] -- ^ A figure with an optional caption.
  | FigCaption [Attr] [HTMLBody] -- ^ The caption of a figure.
  | -- | An image with a text alternative.
    Img
      File -- ^ Image location.
      Text -- ^ Alternative text.
      [Attr]
  | RawText Text -- ^ Plain text escaped by the renderer.
  | Custom CustomTag [Attr] [HTMLBody] -- ^ An element with a custom tag name.
  | Comment Text -- ^ A comment. 'htmlComment' checks its text.
  deriving (Show, Eq)

-- | Internal: The nodes directly inside a node. List items, table cells and
-- description-list items are not 'HTMLBody' nodes, so their contents are
-- returned in their place.
bodyChildren :: HTMLBody -> [HTMLBody]
bodyChildren (Div _ nodes) = nodes
bodyChildren (Paragraph _ nodes) = nodes
bodyChildren (TextFormat _ _ nodes) = nodes
bodyChildren (Heading _ _ nodes) = nodes
bodyChildren (List _ _ items) = concatMap listItemContents items
  where
    listItemContents (LItem _ nodes) = nodes
bodyChildren (Section _ nodes) = nodes
bodyChildren (Table _ rows) = concatMap rowContents rows
  where
    rowContents (Row _ cells) = concatMap cellContents cells
    cellContents (THeader _ nodes) = nodes
    cellContents (TData _ nodes) = nodes
bodyChildren (DescriptionList _ items) = concatMap itemContents items
  where
    itemContents (DTerm _ nodes) = nodes
    itemContents (DDetails _ nodes) = nodes
bodyChildren (Anchor _ _ nodes) = nodes
bodyChildren (Figure _ nodes) = nodes
bodyChildren (FigCaption _ nodes) = nodes
bodyChildren Img{} = []
bodyChildren RawText{} = []
bodyChildren (Custom _ _ nodes) = nodes
bodyChildren Comment{} = []

instance IsString HTMLBody where
  fromString = RawText . T.pack

-- TODO: Support more tags
-- https://www.w3schools.com/tags/default.asp

type Relation = Text

-- | Target link
type URL = Text

-- | File name or file path.
type File = Text

-- | Text format
data Format
  = Bold -- ^ Bold text.
  | Emphasis -- ^ Emphasized text.
  | Subscript -- ^ Subscript text.
  | Superscript -- ^ Superscript text.
  | Span -- ^ A generic inline container.
  deriving (Show, Eq)

-- | Heading level
data HeadingLevel
  = H1 -- ^ Level 1, the highest.
  | H2 -- ^ Level 2.
  | H3 -- ^ Level 3.
  | H4 -- ^ Level 4.
  | H5 -- ^ Level 5.
  | H6 -- ^ Level 6, the lowest.
  deriving (Show, Eq, Enum, Bounded)

-- * Conversions

-- | Converts a 0-indexed integer to a heading level (capped at H6).
toHLevel :: Int -> HeadingLevel
toHLevel 0 = H1
toHLevel 1 = H2
toHLevel 2 = H3
toHLevel 3 = H4
toHLevel 4 = H5
toHLevel _ = H6

-- | List type
data ListType
  = Ordered -- ^ A numbered list.
  | Unordered -- ^ A bulleted list.
  deriving (Show, Eq)

-- | Ordered/unordered list structure
data LItem
  = LItem [Attr] [HTMLBody] -- ^ One item of a list.
  deriving (Show, Eq)

-- | Description list elements
data DItem
  = DTerm [Attr] [HTMLBody] -- ^ A term in a description list.
  | DDetails [Attr] [HTMLBody] -- ^ The description of a term.
  deriving (Show, Eq)

-- | Table structure
data Row
  = Row [Attr] [Cell] -- ^ One row of a table.
  deriving (Show, Eq)

-- | A cell in a table row.
data Cell
  = THeader [Attr] [HTMLBody] -- ^ A header cell.
  | TData [Attr] [HTMLBody] -- ^ A data cell.
  deriving (Show, Eq)

-- | A 'CustomTag' is either (a) an ill-supported HTML-spec. node (ill-supported
-- by 'HTMLBody', that is) or (b) a purely custom one.
-- Use 'customTag' to validate the tag name.
newtype CustomTag = CT Text
  deriving (Show, Eq, Ord)

-- | How the renderer handles a custom element.
data TagType
  = Standard -- ^ Render the contents between start and end tags.
  | Void -- ^ Render only a start tag, without contents.
  deriving (Show, Eq)

-- | Tag names are used within element start tags and end tags to give the
-- element’s name. HTML elements all have names that only use characters in
-- the range 0–9, a–z, and A–Z.
customTag :: Text -> CustomTag
customTag t
  | isSanitary t = CT t
  | otherwise = error $ "Bad custom tag name: " <> T.unpack t

isSanitary :: Text -> Bool
isSanitary t = not (T.null t) && isAsciiLetter (T.head t) && T.all isAllowedChar t
  where
    -- The first character must be a letter
    isAsciiLetter c = isAsciiLower c || isAsciiUpper c
    isAllowedChar c = isAsciiLetter c || isDigit c || c == '-'

-- * Smart Constructors

-- | Create a comment. Returns 'Left' if the text holds @-->@, because HTML
-- has no escape for it. In @\<!-- a --> b -->@ the comment ends at the
-- first @-->@, and @ b -->@ shows as text.
htmlComment :: Text -- ^ Comment text without @-->@.
            -> Either String HTMLBody
htmlComment text
  | "-->" `T.isInfixOf` text = Left "Comments cannot contain \"-->\"."
  | otherwise = Right (Comment text)

-- | Create a link. Returns 'Left' if the contents hold another link at any
-- depth. In the example below, a browser closes the first link when the
-- second starts, so the link to @/a@ is empty.
--
-- > <a href="/a"><a href="/b">x</a></a>
htmlAnchor :: URL -- ^ Link destination.
           -> [Attr] -- ^ Link attributes.
           -> [HTMLBody] -- ^ Link contents without nested links.
           -> Either String HTMLBody
htmlAnchor url attrs contents
  | any containsAnchor contents = Left "Anchors cannot contain anchors."
  | otherwise = Right (Anchor url attrs contents)

-- | Internal: Whether a node is an 'Anchor' or has one inside, at any depth.
containsAnchor :: HTMLBody -> Bool
containsAnchor Anchor{} = True
containsAnchor node = any containsAnchor (bodyChildren node)

-- | Create an attribute. The name must start with an ASCII letter and hold
-- only ASCII letters, digits and @-@; any other name calls 'error'. Without
-- this check, @attr "a b" "x"@ would print @a b="x"@, which a browser reads
-- as two attributes.
attr :: Text -- ^ Attribute name.
     -> Text -- ^ Value, or empty text for a bare attribute.
     -> Attr
attr key value
  | isSanitary key = Attr key value
  | otherwise = error $ "Bad attribute name: " <> T.unpack key

-- | Creates an id attribute.
id_ :: Text -> Attr
id_ = attr "id"

-- | Creates a class attribute from a list of class names.
class_ :: [Text] -> Attr
class_ = attr "class" . T.unwords

-- | Wraps 'Text' into a 'RawText' 'HTMLBody'.
rawText :: Text -> HTMLBody
rawText = RawText

-- | Wraps a 'String' into a 'RawText' 'HTMLBody'.
rawText' :: String -> HTMLBody
rawText' = fromString

-- | Internal: Helper for formatting text.
textFormat :: Format -> [Attr] -> Text -> HTMLBody
textFormat fmt attrs txt = TextFormat fmt attrs [RawText txt]

-- | Smart constructors for formatting text.
bold, emphasis, subscript, superscript, span :: [Attr] -> Text -> HTMLBody
bold = textFormat Bold
emphasis = textFormat Emphasis
subscript = textFormat Subscript
superscript = textFormat Superscript
span = textFormat Span

-- | Smart constructors for formatting HTML elements.
bold_, emphasis_, subscript_, superscript_ :: [HTMLBody] -> HTMLBody
bold_ = TextFormat Bold []
emphasis_ = TextFormat Emphasis []
subscript_ = TextFormat Subscript []
superscript_ = TextFormat Superscript []

-- | Smart constructors for 'span' elements.
span_ :: [Attr] -> [HTMLBody] -> HTMLBody
span_ = TextFormat Span

-- | Create a heading of one level: 'h1' uses 'H1', 'h2' uses 'H2', and so on.
h1, h2, h3, h4, h5, h6 :: [Attr] -- ^ Heading attributes.
                       -> [HTMLBody] -- ^ Heading contents.
                       -> HTMLBody
h1 = Heading H1
h2 = Heading H2
h3 = Heading H3
h4 = Heading H4
h5 = Heading H5
h6 = Heading H6

-- | Creates a figure containing an image and a caption. The first list of
-- attributes is applied to the figure; the second is applied to the image.
figureImage :: [Attr] -> [Attr] -> File -> Text -> Text -> HTMLBody
figureImage attrsFig attrsImg src altText captionTxt =
  Figure attrsFig [Img src altText attrsImg, FigCaption [] [RawText captionTxt]]

-- | Create a script. Returns 'Left' if the text holds @\</script@ in any
-- letter case, because a browser can end the script there: with
-- @a\</script>b@ the script is @a@ and @b@ appears on the page. The @>@ is
-- left out of the check because @\</script >@ also ends a script.
htmlScript :: [Attr] -- ^ Script attributes.
           -> Text -- ^ Script text, which may be empty.
           -> Either String HTMLHead
htmlScript attrs text
  | "</script" `T.isInfixOf` T.toLower text =
      Left "Scripts cannot contain \"</script\"."
  | otherwise = Right (Script attrs text)

-- | Create a script without attributes using the same check as 'htmlScript'.
inlineScript :: Text -- ^ Inline script text.
             -> Either String HTMLHead
inlineScript = htmlScript []

-- | Creates an external script. Requires a source file/URL and allows optional
-- attributes.
externalScript :: File -> [Attr] -> HTMLHead
externalScript src attrs = Script (attr "src" src : attr "type" "text/javascript" : attrs) mempty

-- | Create the link to the CSS file.
stylesheet :: Text -> HTMLHead
stylesheet css = Link "stylesheet" (css <> ".css") [attr "type" "text/css"]
