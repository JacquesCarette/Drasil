-- | Default file names for Drasil's generated software package artifacts.
module Drasil.Metadata.Software.FileNames (
  doxConfigName, makefileName, sampleInputName, readMeName
) where

-- | Default file name for the generated Doxygen configuration file ("doxConfig").
doxConfigName :: FilePath
doxConfigName = "doxConfig"

-- | Default file name for the generated Makefile ("Makefile").
makefileName :: FilePath
makefileName = "Makefile"

-- | Default file name for the generated sample input file ("input.txt").
sampleInputName :: FilePath
sampleInputName = "input.txt"

-- | Default file name for the generated README ("README.md").
readMeName :: FilePath
readMeName = "README.md"
