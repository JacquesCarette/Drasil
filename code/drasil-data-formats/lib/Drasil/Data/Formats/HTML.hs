-- | HTML documents and fragments. Use 'customTag' to validate tag names
-- and 'htmlComment' to check comment text.
module Drasil.Data.Formats.HTML
  ( -- * HTML
    HTML (..),
    HTMLBody (Div, Paragraph, TextFormat, Heading, List, Section, Table,
              DescriptionList, Anchor, Figure, FigCaption, Img, RawText,
              Custom),
    HTMLHead (..), TagType (..), CustomTag,
    Attr (..), Format (..), HeadingLevel (..), Row (..), Cell (..),
    LItem (..), DItem (..), ListType (..),
    -- * Smart constructors
    attr, id_, class_, rawText, rawText', customTag, htmlComment,
    bold, bold_, emphasis, emphasis_, subscript, subscript_,
    superscript, superscript_, span, span_, toHLevel, figureImage,
    inlineScript, externalScript, stylesheet,
    -- * Rendering
    module Drasil.Data.Formats.HTML.Render,
  )
where

import Drasil.Data.Formats.HTML.Core
import Drasil.Data.Formats.HTML.Render
import Prelude hiding (span)
