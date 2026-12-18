module Spec.Drasil.Data.Formats (formatsTest) where

import Spec.Drasil.Data.Formats.CSV (csvTests)
import Spec.Drasil.Data.Formats.JSON (jsonTests)
import Spec.Drasil.Data.Formats.Jupyter (jupyterTests)
import Spec.Drasil.Data.Formats.HTML (htmlTests)
import Spec.Drasil.Data.Formats.Markdown.CommonMark (commonMarkTests)
import Spec.Drasil.Data.Formats.Markdown.CommonMark.Render
  (commonMarkRenderTests)

import Test.Tasty (TestTree, testGroup)

formatsTest :: TestTree
formatsTest =
  testGroup
    "Drasil.Data.Formats"
    [ csvTests,
      jsonTests,
      jupyterTests,
      htmlTests,
      commonMarkTests,
      commonMarkRenderTests
    ]
