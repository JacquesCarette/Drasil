-- | Defines types and functions to help generate common LaTeX preamble.
module Drasil.Document.Printers.TeX.Preamble (genPreamble) where

import Data.List (nub)
import Text.PrettyPrint.HughesPJ (text)

import Drasil.Document.Layout.Internal (LayoutObj(..), BibURLStyle(..))

import Drasil.Document.Printers.Common (dollar, brak)
import Drasil.Document.Printers.Config (hyperSettings, fontSize, bibFname)
import Drasil.Document.Printers.TeX.Monad (D, vcat, (%%), nest)
import Drasil.Document.Printers.TeX.Helpers (docclass, command, command1o, command2, command3,
  usepackage, lbrace, rbrace)

-- FIXME: this really shouldn't be in code, it should be data!
-- | LaTeX packages.
data Package = AMSMath      -- ^ Improves information structure for mathematical formulas.
             | BookTabs     -- ^ Enhances quality of tables in the document.
             | Caption      -- ^ Customize the captions in floating environments.
             | FullPage     -- ^ Sets margins and page style.
             | Graphics     -- ^ Manipulate graphical elements.
             | HyperRef     -- ^ Handles cross-referencing within the document.
             | Listings     -- ^ Source code printer for LaTeX.
             | Tikz         -- ^ Create graphical elements.
             | Dot2Tex      -- ^ Create better graphs.
             | AdjustBox    -- ^ Adjustable boxed content.
             | AMSsymb      -- ^ Displays bold math sets (reals, naturals, etc.).
--           | Breqn --line breaks long equations automatically
             | FileContents -- ^ Creates .bib file within .tex file.
             | BibLaTeX     -- ^ Reimplementation of bibliography elements.
             | Tabularray   -- ^ Adds auto column width feature for tables.
             | TabularX     -- ^ Adds \arraybackslash
             | Mathtools    -- ^ Line breaks for long fractions and cases.
             | URL          -- ^ Allows for hyperlinks.
             | FontSpec     -- ^ For utf-8 encoding in lualatex.
             | Unicode      -- ^ For unicode-math in lualatex.
             | EnumItem     -- ^ Contol basic list environments.
             | SVG          -- ^ For rendering svg diagrams.
             | Float        -- ^ For enhanced control over placement of figures and tables.
             deriving Eq

-- | Adds a 'Package' to the LaTeX document.
addPackage :: Package -> D
addPackage AMSMath   = usepackage "amsmath"
addPackage BookTabs  = usepackage "booktabs"
addPackage Caption   = usepackage "caption"
addPackage FullPage  = usepackage "fullpage"
addPackage Graphics  = usepackage "graphics"
addPackage HyperRef  = usepackage "hyperref" %%
                       command "hypersetup" hyperSettings
addPackage Listings  = usepackage "listings"
addPackage Tikz      = usepackage "tikz" %%
                       command "usetikzlibrary" "arrows.meta, shapes"
addPackage Dot2Tex   = usepackage "dot2texi"
addPackage AdjustBox = usepackage "adjustbox"
addPackage AMSsymb   = usepackage "amssymb"
--addPackage Breqn     = usepackage "breqn"
addPackage FileContents = usepackage "filecontents"
addPackage BibLaTeX  = command1o "usepackage" (Just "backend=bibtex") "biblatex"
addPackage Tabularray = usepackage "tabularray"
addPackage TabularX  = usepackage "tabularx"
addPackage Mathtools = usepackage "mathtools"
addPackage URL       = usepackage "url"
-- Discussed in issue #1819
-- Because we are using LuaLatex, we use fontspec here instead of fontenc
addPackage FontSpec  = usepackage "fontspec"
addPackage Unicode   = usepackage "unicode-math"
addPackage EnumItem  = usepackage "enumitem"
addPackage SVG       = usepackage "svg"
addPackage Float     = usepackage "float"

-- | Common LaTeX commands.
data Def = Bibliography
         | BibHideURLs
         | BibLinkTitles
         | GreaterThan
         | LessThan
         | SetMathFont
         | SymbDescriptionP1
         | SymbDescriptionP2
         | ResizeExpr
         deriving Eq

-- | Define common LaTeX commands.
addDef :: Def -> D
addDef Bibliography  = command "bibliography" bibFname
addDef BibHideURLs   = command "ExecuteBibliographyOptions" "url=false"
-- Links each title to its entry's URL, keeping biblatex's own title formats.
addDef BibLinkTitles = vcat $ pure . text <$>
  [ "\\newbibmacro{linktitle}[1]{\\iffieldundef{url}{#1}{\\href{\\thefield{url}}{#1}}}"
  , "\\DeclareFieldFormat{title}{\\usebibmacro{linktitle}{\\mkbibemph{#1}}}"
  , "\\DeclareFieldFormat[article,inbook,incollection,inproceedings,patent,thesis,unpublished]{title}{\\usebibmacro{linktitle}{\\mkbibquote{#1\\isdot}}}"
  ]
addDef GreaterThan   = command2 "newcommand" "\\gt" "\\ensuremath >"
addDef LessThan      = command2 "newcommand" "\\lt" "\\ensuremath <"
addDef SetMathFont   = command "setmathfont" "Latin Modern Math"
addDef SymbDescriptionP1 = command3 "newlist" "symbDescription" "description" "1"
addDef SymbDescriptionP2 = command1o "setlist" (Just "symbDescription") "noitemsep, topsep=0pt, parsep=0pt, partopsep=0pt"
addDef ResizeExpr = vcat [
    command "newcommand" "\\resizeExpression" <> pure (brak $ text "1") <> lbrace,
    nest 2 $ command2 "adjustbox" "max width=\\linewidth" (dollar "#1"),
    rbrace
  ]

-- | The LaTeX commands that make biblatex present URLs as a 'BibURLStyle' asks.
bibURLDefs :: BibURLStyle -> [Def]
bibURLDefs ExplicitURLs                     = []
bibURLDefs HyperlinkedTitles                = [BibHideURLs, BibLinkTitles]
bibURLDefs HyperlinkedTitlesAndExplicitURLs = [BibLinkTitles]

-- | Generates LaTeX document preamble.
genPreamble :: [LayoutObj] -> D
genPreamble los = let (pkgs, defs) = parseDoc los
  in docclass (show fontSize <> "pt") "article" %%
     vcat (addPackage <$> pkgs) %% vcat (addDef <$> defs)

-- | Helper to gather all preamble information.
parseDoc :: [LayoutObj] -> ([Package], [Def])
parseDoc los' =
  ([FontSpec, FullPage, HyperRef, AMSMath, AMSsymb, Mathtools, Unicode] <>
   nub (concatMap fst res)
  , [SetMathFont, GreaterThan, LessThan] <> nub (concatMap snd res))
  where
    res = parseDoc' <$> los'
    parseDoc' :: LayoutObj -> ([Package], [Def])
    parseDoc' Table{} = ([Tabularray,TabularX,BookTabs,Caption], [])
    parseDoc' (HDiv _ slos _) =
      let res1 = parseDoc' <$> slos in
      let pp = concatMap fst res1 in
      let dd = concatMap snd res1 in
      (pp, dd)
    parseDoc' (Definition ps _) =
      let res1 = concatMap (fmap parseDoc' . snd) ps in
      let pp = concatMap fst res1 in
      let dd = concatMap snd res1 in
      (Tabularray:TabularX:BookTabs:pp,SymbDescriptionP1:SymbDescriptionP2:dd)
    parseDoc' Figure{}     = ([Graphics,Caption, SVG, Float],[])
    parseDoc' Graph{}      = ([Caption,Tikz,Dot2Tex,AdjustBox],[])
    parseDoc' (Bib bus _)  = ([FileContents,BibLaTeX,URL], Bibliography : bibURLDefs bus)
    parseDoc' Header{}     = ([], [])
    parseDoc' Paragraph{}  = ([], [])
    parseDoc' List{}       = ([EnumItem], [])
    parseDoc' EqnBlock{}   = ([AdjustBox], [ResizeExpr])
    parseDoc' Cell{}       = ([], [])
    parseDoc' CodeBlock{}  = ([], [])
