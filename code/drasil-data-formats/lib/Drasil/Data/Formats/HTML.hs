-- | HTML documents and fragments. Use 'customTag' to validate tag names.
-- 'htmlComment' checks comment text. 'htmlScript' and 'inlineScript'
-- check script text.
module Drasil.Data.Formats.HTML
  ( -- * HTML
    HTML (..),
    HTMLBody (Div, Paragraph, TextFormat, Heading, List, Section, Table,
              DescriptionList, Anchor, Figure, FigCaption, Img, RawText,
              Custom),
    HTMLHead (Title, Meta, Link), TagType (..), CustomTag,
    Attr (..), Format (..), HeadingLevel (..), Row (..), Cell (..),
    LItem (..), DItem (..), ListType (..),
    -- * Smart constructors
    attr, id_, class_, rawText, rawText', customTag, htmlComment,
    bold, bold_, emphasis, emphasis_, subscript, subscript_,
    superscript, superscript_, span, span_, toHLevel, figureImage,
    h1, h2, h3, h4, h5, h6,
    htmlScript, inlineScript, externalScript, stylesheet,
    -- * Rendering
    module Drasil.Data.Formats.HTML.Render,
  )
where

import Drasil.Data.Formats.HTML.Core
import Drasil.Data.Formats.HTML.Render
import Prelude hiding (span)
