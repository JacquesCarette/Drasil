{-# LANGUAGE TemplateHaskell #-}
module Language.Drasil.Code.SourceManifest (
  SourceManifest, mkSourceManifest, headers, sources, mainMod
) where

import Control.Lens (makeLenses)

-- | Manifest of generated source files for a program.
data SourceManifest = SourceManifest {
  _headers :: [FilePath],
  _sources :: [FilePath],
  _mainMod :: Maybe FilePath
}
makeLenses ''SourceManifest

-- | Builds a 'SourceManifest' from header paths, source paths, and an optional
-- main module.
mkSourceManifest :: [FilePath] -> [FilePath] -> Maybe FilePath -> SourceManifest
mkSourceManifest = SourceManifest
