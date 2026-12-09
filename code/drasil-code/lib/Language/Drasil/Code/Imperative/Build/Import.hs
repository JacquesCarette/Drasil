{-# LANGUAGE QuasiQuotes #-}

module Language.Drasil.Code.Imperative.Build.Import (
  genMakefile, buildMakefile
) where

import Control.Lens ((^.))
import Data.Containers.ListUtils (nubOrd)
import Data.List (intercalate)
import Data.Maybe (maybeToList)
import System.FilePath.Posix (takeExtension, takeBaseName)
import Text.PrettyPrint.HughesPJ (Doc)
import Utils.Drasil (capitalize)

import Language.Drasil.Choices (ImplementationType(..))
import Language.Drasil.Code.Imperative.Build.AST (asFragment, DocConfig(..),
  BuildConfig(BuildConfig), BuildDependencies(..), Ext(..), includeExt,
  NameOpts(..), nameOpts, Runnable(Runnable), BuildName(..), RunType(..),
  buildAll, buildAllAdditionalName, buildSingle, cppCompiler, executable,
  inCodePackage, interp, interpMM, mainModule, mainModuleFile, nativeBinary,
  osClassDefault, sharedLibrary, withExt)
import Language.Drasil.Code.Lang (Lang(..))
import Language.Drasil.Code.SourceManifest (SourceManifest,
  headers, sources, mainMod)

import Drasil.FileHandling (FileLayout, file, ps)
import Drasil.GOOL (FileData(..), ProgData(..))
import Drasil.Makefile (Annotation, (+:+), printMakefile, makeS, MakeString, mkFile, mkRule,
  mkCheckedCommand, mkFreeVar, mkMakefile)
import Drasil.Metadata (watermark)
import Drasil.Metadata.Software.FileNames (makefileName)

-- | Generates a Makefile for the target language.
genMakefile :: Lang -> [FilePath] -> ImplementationType -> Maybe DocConfig ->
  SourceManifest -> ProgData -> FileLayout
genMakefile l libPaths it docCfg s pd =
  let bc = langBuildConfig l libPaths it
      run = case it of
        Library -> Nothing
        Program -> langRunnable l libPaths
  in file [ps|{makefileName}|] (buildMakefile docCfg bc run s pd)

-- | Build configuration for a target language.
langBuildConfig :: Lang -> [FilePath] -> ImplementationType -> Maybe BuildConfig
langBuildConfig Java   = jBuildConfig
langBuildConfig CSharp = csBuildConfig
langBuildConfig Cpp    = cppBuildConfig
langBuildConfig Swift  = swiftBuildConfig
langBuildConfig _      = \_ _ -> Nothing

-- | Runnable configuration for a target language.
langRunnable :: Lang -> [FilePath] -> Maybe Runnable
langRunnable Python = const $ interpMM "python3"
langRunnable Java   = jRunnable
langRunnable CSharp = const $ interp executable nameOpts "mono" []
langRunnable Cpp    = const nativeBinary
langRunnable Swift  = const nativeBinary
langRunnable Julia  = const $ interpMM "julia"
langRunnable Matlab = const $ interpMM "octave"

-- | Creates a Makefile.
buildMakefile :: Maybe DocConfig -> Maybe BuildConfig -> Maybe Runnable ->
  SourceManifest -> ProgData -> Doc
buildMakefile d b r s m = printMakefile $ mkMakefile $ maybe [mkRule (openingComments m) buildTarget [] []]
  (\(BuildConfig comp onm anm bt) ->
  let outnm = maybe (asFragment "") (renderBuildName s m nameOpts) onm
      addnm = maybe (asFragment "") (renderBuildName s m nameOpts) anm
  in [
  mkRule (openingComments m) buildTarget [outnm] [],
  mkFile [] outnm (makeS . filePath <$> progMods m) $
    mkCheckedCommand . foldr (+:+) mempty <$>
      comp (getCompilerInput bt s m) outnm addnm
  ]) b <> foldMap (\(Runnable nm no ty) -> [
  mkRule [] (makeS "run") [buildTarget] [
    mkCheckedCommand $ buildRunTarget (renderBuildName s m no nm) ty +:+
    mkFreeVar "RUNARGS"
    ]
  ]) r <> foldMap (\(DocConfig dps cmds) -> [
    mkRule [] (makeS "doc") (dps <> getCommentedFiles s) cmds
  ]) d where
    buildTarget = makeS "build"

openingComments :: ProgData -> Annotation
openingComments m = [watermark, "Project Name: " <> progName m, progPurpAdd m]

-- | Helper that renders project purpose into a string if there is one.
progPurpAdd :: ProgData -> String
progPurpAdd m
  | not (null $ progPurp m) = "Project Purpose: " <> capitalize (progPurp m)
  | otherwise = ""

-- | Helper that renders information into a MakeString. Dependent on the 'BuildName' criteria.
renderBuildName :: SourceManifest -> ProgData -> NameOpts -> BuildName -> MakeString
renderBuildName s _ _ BMain = makeS $ maybe (error "Main module missing")
  takeBaseName (s ^. mainMod)
renderBuildName _ p _ BPackName = makeS (progName p)
renderBuildName s p o (BPack a) = renderBuildName s p o BPackName <>
  makeS (packSep o) <> renderBuildName s p o a
renderBuildName s p o (BWithExt a e) = renderBuildName s p o a <>
  if includeExt o then renderExt e (takeSrc $ s ^. sources) else makeS ""
  where takeSrc (src:_) = src
        takeSrc [] = error "Generated code has no source files"

-- | Helper that renders an extension onto a 'FilePath'.
renderExt :: Ext -> FilePath -> MakeString
renderExt CodeExt f = makeS $ takeExtension f
renderExt (OtherExt e) _ = e

-- | Helper that records the compiler input information.
getCompilerInput :: BuildDependencies -> SourceManifest -> ProgData -> [MakeString]
getCompilerInput BcSource s _ = makeS <$> s ^. sources
getCompilerInput (BcSingle n) s p = [renderBuildName s p nameOpts n]

-- | Helper that retrieves commented files.
getCommentedFiles :: SourceManifest -> [MakeString]
getCommentedFiles s = makeS <$> nubOrd (s ^. headers <>
  maybeToList (s ^. mainMod))

-- | Helper that builds and runs a target.
buildRunTarget :: MakeString -> RunType -> MakeString
buildRunTarget fn Standalone = makeS "./" <> fn
buildRunTarget fn (Interpreter i) = foldr (+:+) mempty $ i <> [fn]

-- Language-specific build & run configurations --

jNameOpts :: NameOpts
jNameOpts = NameOpts {
  packSep = ".",
  includeExt = False
}

jBuildConfig :: [FilePath] -> ImplementationType -> Maybe BuildConfig
jBuildConfig fs Program = buildSingle (\i _ -> [asFragment "javac" : fmap
  asFragment (jClassPath fs) <> i]) (withExt (inCodePackage mainModule)
  ".class") $ inCodePackage mainModuleFile
jBuildConfig fs Library = buildAllAdditionalName (\i o a ->
  [asFragment "javac" : fmap asFragment (jClassPath fs) <> i,
    fmap asFragment ["jar", "-cvf"] <> [o, a]])
  (BWithExt BPackName $ OtherExt $ asFragment ".jar") BPackName

jRunnable :: [FilePath] -> Maybe Runnable
jRunnable fs = interp (flip withExt ".class" $ inCodePackage mainModule)
  jNameOpts "java" (jClassPath fs)

jClassPath :: [FilePath] -> [String]
jClassPath [] = []
jClassPath fs = ["-cp", "\"" <> intercalate ":" (fs <> ["."]) <> "\""]

csBuildConfig :: [FilePath] -> ImplementationType -> Maybe BuildConfig
csBuildConfig fs it = buildAll (\i o -> [osClassDefault "CSC" "csc" "mcs"
  : target it <> [asFragment "-out:" <> o] <> fmap (asFragment . ("-r:" <>)) fs
  <> i]) (outName it)
  where target Library = [asFragment "-t:library"]
        target Program = []
        outName Library = sharedLibrary
        outName Program = executable

cppBuildConfig :: [FilePath] -> ImplementationType -> Maybe BuildConfig
cppBuildConfig fs it = buildAll (\i o -> [cppCompiler : i <> fmap asFragment
  ("--std=c++11" : target it <> ["-o"]) <> [o] <> concatMap (\f -> fmap
  asFragment ["-I", f]) fs]) (outName it)
  where target Library = ["-shared", "-fPIC"]
        target Program = []
        outName Library = sharedLibrary
        outName Program = executable

swiftBuildConfig :: [FilePath] -> ImplementationType -> Maybe BuildConfig
swiftBuildConfig fs it = buildAll (\i o -> [asFragment "swiftc" : i <>
  [asFragment "-o", o] <> concatMap (\f -> asFragment <$> ["-I", f]) fs <>
  asLib it]) (outName it)
  where asLib Library = [asFragment "-emit-library"]
        asLib Program = []
        outName Library = sharedLibrary
        outName Program = executable
