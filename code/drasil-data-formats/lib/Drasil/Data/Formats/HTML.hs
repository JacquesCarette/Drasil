-- | HTML documents and fragments.
--
-- The constructors @CT@, @Attr@, @Comment@, @Script@ and @Anchor@ are not
-- exported. Build those values with the functions below, which check their
-- input:
--
-- * 'customTag' and 'attr' call 'error' on a bad name.
-- * 'htmlComment', 'htmlScript', 'inlineScript' and 'htmlAnchor' return
--   'Left' with a message.
--
-- The checks do not know what the tag of a 'Custom' element means. For
-- example, 'htmlAnchor' accepts a custom @a@ element inside a link.
module Drasil.Data.Formats.HTML
  ( -- * HTML
    HTML (..),
    HTMLBody (Div, Paragraph, TextFormat, Heading, List, Section, Table,
              DescriptionList, Figure, FigCaption, Img, RawText, Custom),
    HTMLHead (Title, Meta, Link), TagType (..), CustomTag,
    Attr, Format (..), HeadingLevel (..), Row (..), Cell (..),
    LItem (..), DItem (..), ListType (..),
    -- * Smart constructors
    attr, id_, class_, rawText, rawText', customTag, htmlComment, htmlAnchor,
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
