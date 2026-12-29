{-# LANGUAGE QuasiQuotes #-}
-- | Defines generation functions for SCS code packages.
module Language.Drasil.Code.Imperative.Generator (
  SomeProgGenerator(..),
  generator, generateCode, generateCodeCpp, generateCodeProc, toFileLayout
) where

import Control.Lens ((^.))
import Control.Monad.State (get, evalState, runState)
import qualified Data.Set as Set (fromList)
import Data.Map (fromList, member, keys, elems)
import qualified Data.Map as M
import Data.Maybe (maybeToList)
import Text.PrettyPrint.HughesPJ (empty, isEmpty, vcat)

import Drasil.FileHandling (FileLayout, file, directory, exactFile, ps)
import Language.Drasil
import Drasil.GOOL (OOProg, FS, VisibilityTag(..), headers, sources, mainMod,
  ProgData(..), initialState, FileData(..), modDoc)
import qualified Drasil.GOOL as OO (GSProgram, ProgramSym(..), unCI, gsUnwrap)
import Drasil.GProc (ProcProg, NativeVector)
import qualified Drasil.GProc as Proc (GSProgram, ProgramSym(..))
import Language.Drasil.Printers (Notation(..))
import qualified Language.Drasil.Layout.Hacky as Hack
import Drasil.Code.Printers.Plain (oneLineSentenceDoc)
import Drasil.System (HasSystemMeta(..), HasProjectName(..))

import Language.Drasil.Code.Imperative.ConceptMatch (chooseConcept)
import Language.Drasil.Code.Imperative.Descriptions (unmodularDesc)
import Language.Drasil.Code.Imperative.SpaceMatch (chooseSpace)
import Language.Drasil.Code.Imperative.GenerateGOOL (ClassType(..),
  genModuleWithImports, genModuleWithImportsProc)
import Language.Drasil.Code.Imperative.Dossier (genDossier)
import Language.Drasil.Code.Imperative.GenODE (chooseODELib)
import Language.Drasil.Code.Imperative.Helpers (liftS)
import Language.Drasil.Code.Imperative.Import (genModDef, genModDefProc,
  genModFuncs, genModFuncsProc, genModClasses)
import Language.Drasil.Code.Imperative.Modules (genInputMod, genInputModProc,
  genConstClass, genConstMod, checkConstClass, genInputClass,
  genInputConstraints, genInputConstraintsProc, genInputDerived,
  genInputDerivedProc, genInputFormat, genInputFormatProc, genMain, genMainProc,
  genMainFunc, genMainFuncProc, genCalcMod, genCalcModProc, genCalcFunc,
  genCalcFuncProc, genOutputFormat, genOutputFormatProc, genOutputMod,
  genOutputModProc)
import Language.Drasil.Code.Imperative.DrasilState (GenState, DrasilState(..),
  ScopeType(..), designLog, modExportMap, clsDefMap, genICName,
  makeSoftwareDossierInfo, makeChoicesInfo, HasChoices(..))
import Language.Drasil.Code.SourceManifest (mkSourceManifest)
import Language.Drasil.Code.ExtLibImport (auxMods, imports, modExports)
import Language.Drasil.Code.Lang (Lang(..))
import Language.Drasil.Choices (Choices(..), Modularity(..), Architecture(..),
  Visibility(..), DataInfo(..), Constraints(..), choicesSent, DocConfig(..),
  LogConfig(..), OptionalFeatures(..), InternalConcept(..))
import Language.Drasil.CodeSpec (CodeSpec, HasCodeSpec(..), getODE,
  HasAbstractICOProgram(..))

-- | Initializes the generator's 'DrasilState'.
-- 'String' parameter is a string representing the date.
-- \['Expr'\] parameter is the sample input values provided by the user.
generator :: Lang -> String -> [Expr] -> Choices -> CodeSpec -> DrasilState
generator l dt sd chs cs = let
  sdsInfo = makeSoftwareDossierInfo
    (doxVerbosity $ docConfig $ optFeats chs) (auxFiles $ optFeats chs) sd
  choices = makeChoicesInfo
    (modularity $ architecture chs)
    (impType $ architecture chs)
    (inputStructure $ dataInfo chs)
    (constStructure $ dataInfo chs)
    (constRepr $ dataInfo chs)
    mcm
    (chooseSpace l chs)
    (onSfwrConstraint $ srsConstraints chs)
    (onPhysConstraint $ srsConstraints chs)
    (comments $ docConfig $ optFeats chs)
    (showDate $ dates $ docConfig $ optFeats chs)
    (logFile $ logConfig $ optFeats chs)
    (logging $ logConfig $ optFeats chs)
    (icNames chs)
  in DrasilState {
  -- constants
  _dsCodeSpec = cs,
  printfo = pinfo,
  _choices = choices,
  modules = modules',
  extLibNames = nms,
  extLibMap = fromList elmap,
  libPaths = maybeToList pth,
  eMap = mem,
  libEMap = lem,
  clsMap = cdm,
  defSet = Set.fromList $ keys mem <> keys cdm,
  getVal = folderVal chs,
  _softwareDossierInfo = sdsInfo,
  -- stateful
  currentModule = "",
  currentClass = "",
  _designLog = des,
  _loggedSpaces = [], -- Used to prevent duplicate logs added to design log
  currentScope = Global
}
  where pinfo = Hack.piSys (cs ^. systemdb) Implementation Scientific
        (mcm, concLog) = runState (chooseConcept chs) []
        showDate Show = dt
        showDate Hide = ""
        ((pth, elmap, lname), libLog) = runState (chooseODELib l $ getODE $ extLibs chs) []
        els = snd <$> elmap
        nms = [lname]
        mem = modExportMap cs chs modules'
        lem = fromList (concatMap (^. modExports) els)
        cdm = clsDefMap cs chs modules'
        modules' = (cs ^. mods) <> concatMap (^. auxMods) els
        nonPrefChs = choicesSent chs
        des = vcat $
          oneLineSentenceDoc pinfo <$> (nonPrefChs <> concLog <> libLog)

-- OO Versions --

data SomeProgGenerator where
  SomeProgGenerator
    :: forall repr prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
       . (Monad repr, OOProg repr prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
    => (repr prg -> ProgData) -> SomeProgGenerator

-- | Generates a package with the given 'DrasilState'. The passed
-- un-representation functions determine which target language the package will
-- be generated in.
generateCode :: Lang -> SomeProgGenerator -> DrasilState -> FileLayout
generateCode l (SomeProgGenerator unReprProg) g =
  let dirName = getDir l
      ((prog, progDossier), ds) = runState (genPackage l unReprProg) g
      designLogFile = [file [ps|designLog.txt|] (ds ^. designLog) |
                        not $ isEmpty $ ds ^. designLog]
      initFile = [exactFile [ps|__init__.py|] empty | l == Python]
      packageFiles = toFileLayout (progMods prog) <> progDossier
        <> designLogFile <> initFile
  in
    directory
      [ps|{dirName}|]
      packageFiles

-- | Generates a C++ package with the given 'DrasilState'. The passed
-- un-representation functions should be for C++ source and header, respectively
generateCodeCpp :: SomeProgGenerator -> SomeProgGenerator -> DrasilState -> FileLayout
generateCodeCpp (SomeProgGenerator unReprSrc) (SomeProgGenerator unReprHdr) g =
  let dirName = getDir Cpp
      ((prog, progDossier), dsSrc) = runState (genPackageCpp unReprSrc unReprHdr) g

      designLogFile = [file [ps|designLog.txt|] (dsSrc ^. designLog) |
                        not $ isEmpty $ dsSrc ^. designLog]
      packageFiles = toFileLayout (progMods prog) <> progDossier <> designLogFile
  in
    directory [ps|{dirName}|] packageFiles

-- | Internal: Converts a list of `FileData` to a `FileLayout`.
toFileLayout :: [FileData] -> [FileLayout]
toFileLayout fc =
  let
    root = foldl (\m f -> insertFile (filePath f, modDoc $ fileMod f) m) M.empty fc

    entryToLayout (n, File d) = file [ps|{n}|] d
    entryToLayout (n, Folder m) = directory [ps|{n}|] $ entryToLayout <$> M.assocs m
  in
    entryToLayout <$> M.assocs root

data Entry a = File a | Folder (M.Map String (Entry a))
  deriving (Show)

insertFile :: (String, a) -> M.Map String (Entry a) -> M.Map String (Entry a)
insertFile (p, d) m =
  if '/' `elem` p
    then
      let (fname, rest) = break (== '/') p
          folderM = case M.findWithDefault (Folder M.empty) fname m of
                      File _   -> dupError fname
                      Folder f -> f
      in M.insert fname (Folder $ insertFile (drop 1 rest, d) folderM) m
    else M.insertWith (\_ -> dupError p) p (File d) m
  where
    dupError fname = error $ "A file or folder with name '" <> fname <> "' already exists."

-- | Generates a package, including a Makefile, sample input file, and Doxygen
-- configuration file (all subject to the user's choices).
-- The passed un-representation function determines which target language the
-- package will be generated in.
-- GOOL's static code analysis interpreter is called to initialize the state
-- used by the language renderer.
genPackage
  :: (OOProg progRepr prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Lang
  -> (progRepr prg -> ProgData)
  -> GenState (ProgData, [FileLayout])
genPackage l unRepr = do
  ci <- genProgram
  p <- genProgram
  let info = OO.gsUnwrap $ OO.unCI $ evalState ci initialState
      (reprPD, s) = runState p info
      fileInfoState = mkSourceManifest (s ^. headers) (s ^. sources) (s ^. mainMod)
      pd = unRepr reprPD
  dossier <- genDossier l fileInfoState pd
  pure (pd, dossier)

-- | Generates a package, including a Makefile, sample input file, and Doxygen
-- configuration file (all subject to the user's choices).
-- The passed un-representation functions should be for C++ source and heeader,
-- respectively.
-- GOOL's static code analysis interpreter is called to initialize the state
-- used by the language renderer.
genPackageCpp
  ::
    ( OOProg progRepr prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
    , OOProg progRepr' prg' file' mod' cls' stvr' mthd' attch' vis' param' bod' block' stmt' var' scope' val' binder' typ'
    )
  => (progRepr prg -> ProgData)
  -> (progRepr' prg' -> ProgData)
  -> GenState (ProgData, [FileLayout])
genPackageCpp unReprSrc unReprHdr = do
  ci <- genProgram
  p <- genProgram
  p' <- genProgram
  let info = OO.gsUnwrap $ OO.unCI $ evalState ci initialState
      (pSrc, gsSrc) = runState p info
      pdSrc = unReprSrc pSrc
      (pHdr, gsHdr) = runState p' info
      pdHdr = unReprHdr pHdr
      pd = pdSrc {progMods = progMods pdHdr <> progMods pdSrc}
      fileInfoState = mkSourceManifest (reverse $ gsHdr ^. headers) (reverse $ gsSrc ^. sources) (gsSrc ^. mainMod)
  dossier <- genDossier Cpp fileInfoState pd
  pure (pd, dossier)

-- | Generates an SCS program based on the problem and the user's design choices.
genProgram
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => GenState (OO.GSProgram r prg)
genProgram = do
  g <- get
  ms <- chooseModules $ g ^. modular
  let n = g ^. projAbrv
  -- FIXME: The below code does `Doc -> String` conversion!
  let p = show $ oneLineSentenceDoc (printfo g) $ foldlSent $ g ^. purpose
  pure $ OO.prog n p ms

-- | Generates either a single module or many modules, based on the users choice
-- of modularity.
chooseModules
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => Modularity -> GenState [FS (r file)]
chooseModules Unmodular = liftS genUnmodular
chooseModules Modular = genModules

-- | Generates an entire SCS program as a single module.
genUnmodular
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => GenState (FS (r file))
genUnmodular = do
  g <- get
  umDesc <- unmodularDesc
  giName <- genICName GetInput
  dvName <- genICName DerivedValuesFn
  icName <- genICName InputConstraintsFn
  let n = g ^. projAbrv
      cls = any (`member` clsMap g) [giName, dvName, icName]
  genModuleWithImports n umDesc (concatMap (^. imports) (elems $ extLibMap g))
    (genMainFunc
      : fmap (fmap Just) (fmap genCalcFunc (g ^. execOrder)
        <> concatMap genModFuncs (modules g))
      <> ((if cls then [] else [genInputFormat Pub, genInputDerived Pub,
        genInputConstraints Pub]) <> [genOutputFormat]))
    ([genInputClass Auxiliary, genConstClass Auxiliary]
      <> fmap (fmap Just) (concatMap genModClasses $ modules g))

-- | Generates all modules for an SCS program.
genModules
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => GenState [FS (r file)]
genModules = do
  g <- get
  mn     <- genMain
  inp    <- genInputMod
  con    <- genConstMod
  cal    <- genCalcMod
  out    <- genOutputMod
  moddef <- traverse genModDef (modules g) -- hack ?
  pure $ mn : inp <> con <> (cal : out <> moddef)

-- Procedural Versions --

-- | Generates a package with the given 'DrasilState'. The passed
-- un-representation functions determine which target language the package will
-- be generated in.
generateCodeProc
  ::
    ( NativeVector progRepr val typ
    , ProcProg progRepr prg file mod mthd vis param bod block stmt var scope val binder typ
    )
  => Lang
  -> (progRepr prg -> ProgData)
  -> DrasilState
  -> FileLayout
generateCodeProc l unReprProg g =
  let dirName = getDir l
      ((prog, progDossier), ds) = runState (genPackageProc l unReprProg) g
      designLogFile = [file [ps|designLog.txt|] (ds ^. designLog) |
                        not $ isEmpty $ ds ^. designLog]
      packageFiles = toFileLayout (progMods prog) <> progDossier
        <> designLogFile
  in
    directory
      [ps|{dirName}|]
      packageFiles

-- | Generates a package, including a Makefile, sample input file, and Doxygen
-- configuration file (all subject to the user's choices).
-- The passed un-representation function determines which target language the
-- package will be generated in.
-- GOOL's static code analysis interpreter is called to initialize the state
-- used by the language renderer.
genPackageProc
  ::
    ( NativeVector progRepr val typ
    , ProcProg progRepr prg file mod mthd vis param bod block stmt var scope val binder typ
    )
  => Lang
  -> (progRepr prg -> ProgData)
  -> GenState (ProgData, [FileLayout])
genPackageProc l unRepr = do
  p <- genProgramProc
  let (reprPD, s) = runState p initialState
      fileInfoState = mkSourceManifest (s ^. headers) (s ^. sources) (s ^. mainMod)
      pd = unRepr reprPD
  dossier <- genDossier l fileInfoState pd
  pure (pd, dossier)

-- | Generates an SCS program based on the problem and the user's design choices.
genProgramProc
  ::
    ( NativeVector r val typ
    , ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ
    )
  => GenState (Proc.GSProgram r prg)
genProgramProc = do
  g <- get
  ms <- chooseModulesProc $ g ^. modular
  let n = g ^. projAbrv
  let p = show $ oneLineSentenceDoc (printfo g) $ foldlSent $ g ^. purpose
  pure $ Proc.prog n p ms

-- | Generates either a single module or many modules, based on the users choice
-- of modularity.
chooseModulesProc
  ::
    ( NativeVector r val typ
    , ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ
    )
  => Modularity -> GenState [FS (r file)]
chooseModulesProc Unmodular = liftS genUnmodularProc
chooseModulesProc Modular = genModulesProc

-- | Generates an entire SCS program as a single module.
genUnmodularProc
  ::
    ( NativeVector r val typ
    , ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ
    )
  => GenState (FS (r file))
genUnmodularProc = do
  g <- get
  umDesc <- unmodularDesc
  giName <- genICName GetInput
  dvName <- genICName DerivedValuesFn
  icName <- genICName InputConstraintsFn
  let n = g ^. projAbrv
      cls = any (`member` clsMap g) [giName, dvName, icName]
  if cls then error "genUnmodularProc: Procedural renderers do not support classes"
  else genModuleWithImportsProc n umDesc (concatMap (^. imports) (elems $ extLibMap g))
        (genMainFuncProc
          : fmap (fmap Just) (fmap genCalcFuncProc (g ^. execOrder)
            <> concatMap genModFuncsProc (modules g))
          <> ([genInputFormatProc Pub, genInputDerivedProc Pub,
              genInputConstraintsProc Pub] <> [genOutputFormatProc]))

-- | Generates all modules for an SCS program.
genModulesProc
  ::
    ( NativeVector r val typ
    , ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ
    )
  => GenState [FS (r file)]
genModulesProc = do
  g <- get
  mn     <- genMainProc
  inp    <- genInputModProc
  con    <- checkConstClass
  cal    <- genCalcModProc
  out    <- genOutputModProc
  moddef <- traverse genModDefProc (modules g) -- hack ?
  if con then error "genModulesProc: Procedural renderers do not support classes"
  else pure $ mn : inp <> (cal : out <> moddef)

-- | Private utilities used in 'generateCode'.
getDir :: Lang -> String
getDir Cpp = "cpp"
getDir CSharp = "csharp"
getDir Java = "java"
getDir Python = "python"
getDir Swift = "swift"
getDir Julia = "julia"
getDir Matlab = "matlab"
