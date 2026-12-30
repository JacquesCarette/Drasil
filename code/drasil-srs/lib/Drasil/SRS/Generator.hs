{-# LANGUAGE QuasiQuotes #-}
module Drasil.SRS.Generator (
  -- * SRS Generator
  genSmithEtAlSrs,
  typeCheckSI
) where

import Prelude hiding (id)
import Control.Lens ((^.))
import Drasil.FileHandling (FileLayout, directory, file, ps)
import Language.Drasil (Stage(Equational))
import Language.Drasil.Document (Document(..), checkToC)
import Language.Drasil.Printers (Notation(Engineering), makeDocument,
  makeProject, BibURLStyle(..))
import qualified Language.Drasil.Layout.Hacky as Hack
import Drasil.Document.Printers (genericCSS, genHTML, genTeX, genMDBook,
  genJupyter, CellLayout(SingleCell), defaultHTMLGO)
import Drasil.Makefile ((+:+), makeS, mkCheckedCommand, mkCommand,
  mkFreeVar, mkFile, mkRule, mkMakefile, printMakefile)
import Drasil.Metadata (watermark)
import Drasil.Data.Formats.HTML (defaultHTMLRO, renderHTML)
import Drasil.Data.Formats.JSON (pretty)
import Drasil.Data.Formats.Jupyter (defaultNotebookRenderOptions, renderJupyter')
import Drasil.System (systemdb)
import qualified Language.Drasil.Sentence.Combinators as S

import Drasil.SRS.DocDecl (SRSDecl, DocSection(TraceabilitySec))
import Drasil.SRS.DocumentLanguage (mkDoc)
import Drasil.SRS.DocumentLanguage.TraceabilityGraph (mkGraphInfo, emptyGraphInfo)
import Drasil.SRS.Generator.Formats (Filename, Format(..))
import Drasil.SRS.Generator.TraceabilityGraphs (outputDot)
import Drasil.SRS.SmithEtAlSRS (SmithEtAlSRS)
import Drasil.SRS.TypeCheck (typeCheckSI)

-- | Generate Drasil's SRS (in HTML, TeX, Jupyter, and MDBook formats).
genSmithEtAlSrs :: BibURLStyle -> SmithEtAlSRS -> SRSDecl -> String -> [FileLayout]
genSmithEtAlSrs bus syst srsDecl srsFileName =
  [ srsLayout,
    outputDot traceyLayout
  ]
  where
    (srsDoc, syst') = mkDoc syst srsDecl S.forT'

    opts = Hack.piSys (syst' ^. systemdb) Equational Engineering bus
    srsLayout =
      directory [ps|SRS|] $
        fmap
          ( \x ->
              let x' = show x
              in directory [ps|{x'}|] $
                    prntDoc srsDoc opts srsFileName x
          )
          [HTML, TeX, Jupyter, MDBook]
    -- Documents without a traceability section get empty traceability graphs.
    traceyLayout
      | any isTraceSec srsDecl = mkGraphInfo syst'
      | otherwise = emptyGraphInfo
    isTraceSec TraceabilitySec = True
    isTraceSec _               = False

-- | Internal: Render an SRS in a specified 'Format' and lay out artifacts into
-- a `[FileLayout]`.
prntDoc :: Document -> Hack.LayoutOptions -> String -> Format -> [FileLayout]
prntDoc d opts _ MDBook =
  mdBookMakefile : genMDBook (makeProject opts d)
prntDoc d opts fn Jupyter =
  [ file [ps|{fn}.ipynb|]
      $ renderJupyter' defaultNotebookRenderOptions pretty
      $ genJupyter SingleCell
      $ makeDocument opts d
  ]
prntDoc d opts fn HTML =
  [ file [ps|{fn}.html|]
      $ renderHTML defaultHTMLRO
      $ genHTML defaultHTMLGO fn
      $ makeDocument opts d,
    file [ps|{fn}.css|] genericCSS
  ]
prntDoc d@(Document _ _ st _) opts fn TeX =
  [ file [ps|{fn}.tex|] $ genTeX (makeDocument opts $ checkToC d) st,
    teXMakefile fn
  ]
prntDoc Notebook {} _ _ TeX = error "cannot render notebooks into LaTeX"

-- | Internal: Basic Makefile suitable for building TeX projects.
teXMakefile :: Filename -> FileLayout
teXMakefile fn = file [ps|Makefile|] $ printMakefile $ mkMakefile [
  mkRule [watermark] (makeS "srs") [pdfName] [],
  mkFile [] pdfName [texFile] [lualatex, bibtex, lualatex, lualatex]]
  where
    lualatex = mkCheckedCommand $ makeS "lualatex" +:+ mkFreeVar "TEXFLAGS"    +:+ makeS fn
    bibtex   = mkCommand        $ makeS "bibtex"   +:+ mkFreeVar "BIBTEXFLAGS" +:+ makeS fn
    pdfName  = makeS $ fn <> ".pdf"
    texFile  = makeS $ fn <> ".tex"

-- | Internal: Basic Makefile suitable for building mdBook projects.
mdBookMakefile :: FileLayout
mdBookMakefile = file [ps|Makefile|] $ printMakefile $ mkMakefile [
  mkRule [watermark] (makeS "build")  [] [mkCheckedCommand $ makeS "mdbook build"],
  mkRule []          (makeS "server") [] [mkCheckedCommand $ makeS "mdbook serve --open"]]
