{-# LANGUAGE OverloadedStrings #-}

-- | General helper functions for printing Drasil documents.
module Drasil.Document.Printers.Common (
  -- * Wrapping
  wrap, paren, brak, brace, pipes, dpipes, angbrac, dollar, quote, dquote,
  ddollars, underscores, asterisks, dasterisks, fSlashes, CanCarryText(..),
  -- * Separation
  ($^$), vsep,
  -- * Text Rendering
  bslash, dbs, assign, eq, lt, gt, leq, geq, dlr, ast, pls, hat, slash, hyph,
  unders, pipe, emptyline,
  -- * Punctuation
  dot, comm,
  -- * Numeric Suffixes
  sufx, sufxer, sufxPrint,
  -- * Bibliographies
  styleBibURLs
) where

import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Prettyprinter qualified as PNew
import Text.PrettyPrint qualified as PLegacy

import Drasil.Document.Layout.Internal (BibRef, BibURLStyle(..), Citation(Cite),
  CiteField(HowPublished, Title), HP (..), Spec(Ref, S), LinkType(External))

class CanCarryText t where
  holdText :: Text -> t

instance CanCarryText String where
  holdText = T.unpack
  {-# INLINE holdText #-}

instance CanCarryText Text where
  holdText = id
  {-# INLINE holdText #-}

instance CanCarryText PLegacy.Doc where
  holdText = PLegacy.text . T.unpack
  {-# INLINE holdText #-}

instance CanCarryText (PNew.Doc ann) where
  holdText = PNew.pretty
  {-# INLINE holdText #-}

type CanTextWrap dt = (Semigroup dt, CanCarryText dt)

wrap :: (CanTextWrap a) => Text -> Text -> a -> a
wrap l r e = holdText l <> e <> holdText r
{-# INLINE wrap #-}

paren, brak, brace, pipes, dpipes, angbrac, dollar, quote, dquote, ddollars,
  underscores, asterisks, dasterisks, fSlashes :: (CanTextWrap a) => a -> a
paren = wrap "(" ")"
brak = wrap "[" "]"
brace = wrap "{" "}"
pipes = wrap "|" "|"
dpipes = pipes . pipes
angbrac = wrap "<" ">"
dollar = wrap "$" "$"
quote = wrap "'" "'"
dquote = wrap "\"" "\""
ddollars = dollar . dollar
underscores = wrap "_" "_"
asterisks = wrap "*" "*"
dasterisks = asterisks . asterisks
fSlashes = wrap "/" "/"

-- | Custom infix operator for concatenating
-- two 'Doc's vertically with an empty line in between.
infixl 5 $^$
($^$) :: PLegacy.Doc -> PLegacy.Doc -> PLegacy.Doc
($^$) a b = a PLegacy.$$ emptyline PLegacy.$$ b

-- | Concatenate a list of 'Doc's vertically
-- with an empty line in between.
vsep :: [PLegacy.Doc] -> PLegacy.Doc
vsep = foldr1 ($^$)

-- | Basic text-rendering helper function.
bslash,dbs,assign,eq,lt,gt,leq,geq,dlr,ast,pls,hat,slash,hyph,unders,pipe,emptyline :: CanCarryText t => t
-- | Single backslash.
bslash    = holdText "\\"
-- | Double backslash.
dbs       = holdText "\\\\"
-- | Variable assignment character ("=").
assign    = holdText "="
-- | Equality character ("==").
eq        = holdText "=="
-- | Less than.
lt        = holdText "<"
-- | Greater than.
gt        = holdText ">"
-- | Less than or equal to.
leq       = holdText "<="
-- | Greater than or equal to.
geq       = holdText ">="
-- | Dollar sign.
dlr       = holdText "$"
-- | Asterisk.
ast       = holdText "*"
-- | Plus.
pls       = holdText "+"
-- | Hat symbol ("^").
hat       = holdText "^"
-- | Forward slash.
slash     = holdText "/"
-- | Hyphen.
hyph      = holdText "-"
-- | Underscore.
unders    = holdText "_"
-- | Pipe.
pipe      = holdText "|"
-- | Empty line.
emptyline = holdText ""

-- | Text-rendering helper for appending a period/decimal point (dot symbol) or a comma.
dot, comm :: (CanTextWrap t) => t -> t
-- | Dot symbol (".")
dot  = (<> holdText ".")
-- | Comma (",")
comm = (<> holdText ",")

--FIXME: move this. It is here for not since TeX and HTML
--       use this for bibliography rendering
-- | Appends a suffix for a number. Used only on single digit 'Int's.
sufx :: Int -> String
sufx 1 = "st"
sufx 2 = "nd"
sufx 3 = "rd"
sufx _ = "th"

-- | Similar to 'sufx' but used on any sized 'Int'.
sufxer :: Int -> String
sufxer x = sufx r <> "."
    where
        r = if mod x 100 `elem` [11, 12, 13] then 0 else mod x 10

sufxPrint :: [CiteField] -> String
sufxPrint fields = if any isUrl fields then "" else " Print."
  where
    isUrl (HowPublished (URL _)) = True
    isUrl (Title (Ref External _ _)) = True -- A title linked to its URL.
    isUrl _ = False

-- | Presents the URL of each entry as the 'BibURLStyle' asks. Unless the style
-- is 'ExplicitURLs', an entry with a URL and a title has its title linked to
-- the URL.
styleBibURLs :: BibURLStyle -> BibRef -> BibRef
styleBibURLs ExplicitURLs = id
styleBibURLs bus = fmap (\(Cite e k fs) -> Cite e k $ linkTitle fs)
  where
    linkTitle fs  -- FIXME: Avoid 3 passes over the list.
      | [url] <- [u | HowPublished (URL (S u)) <- fs]
      , [_]   <- [t | Title t <- fs]
      = mapMaybe (hyperlinkTitle bus url) fs
      | otherwise = fs

-- | Links a title to the URL. 'HyperlinkedTitles' also drops the URL field.
hyperlinkTitle :: BibURLStyle -> String -> CiteField -> Maybe CiteField
hyperlinkTitle _ url (Title t) = Just $ Title $ Ref External url t
hyperlinkTitle HyperlinkedTitles _ (HowPublished (URL _)) = Nothing
hyperlinkTitle _ _ f = Just f
