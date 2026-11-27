{-# LANGUAGE FunctionalDependencies #-}

module JavaRenderer where

import Interface
import Data.Constraint (Dict(..))
import Data.List (intercalate)

data JavaProject = JavaProject
  { projName  :: String
  , projFolders   :: [Folder]
  , projFiles :: [File]
  }

instance Show JavaProject where
  show (JavaProject {projName, projFolders, projFiles}) = unlines $
    [ "Project " ++ projName
    , ""
    , "Folders:"
    , intercalate "\n" (map show projFolders)
    , "Files:"
    , intercalate "\n" (map show projFiles)
    ]

data Folder = Folder
  { fdrName    :: String
  , subFolders :: [Folder]
  , files      :: [File]
  }

instance Show Folder where
  show (Folder {fdrName, subFolders, files}) = unlines $
    [ "Folder " ++ fdrName ++ "{"
    , ""
    , "Sub-Folders:"
    , intercalate "\n" (map show subFolders)
    , "Files:"
    , intercalate "\n" (map show files)
    , "}"
    ]

data File = File
  { flName    :: String
  , classes   :: [Class]
  }

instance Show File where
  show (File {flName, classes}) = unlines $
    [ "File " ++ flName ++ "{"
    , ""
    , "Classes:"
    , intercalate "\n" (map show classes)
    , "}"
    ]

data FileVisibility = FVDefault
  deriving (Show)

data Class = Class
  { cName     :: String
  , cVis      :: ClassVisibility
  , variables :: [JString]
  , methods   :: [Function]
  }

instance Show Class where
  show (Class {cName, cVis, variables, methods}) = unlines $
    [ show cVis ++ " class " ++ cName ++ "{"
    , ""
    , "Variables: " ++ intercalate (", ") (map unJString variables)
    , "Methods:"
    , intercalate "\n" (map show methods)
    , "}"
    ]

data ClassVisibility = CVPublic | CVPackagePrivate
  deriving (Show)

data Function = Function
  { fName      :: String
  , fVis       :: ClassMemberVisibility
  , attachment :: JString
  , parameters :: [JString]
  , body       :: JString
  }
  deriving (Show)

data ClassMemberVisibility =
    CMVPublic
  | CMVProtected -- Nothing maps to this...
  | CMVPackagePrivate
  | CMVClassPrivate
  deriving (Show)

newtype JString = JString {unJString :: String}

instance Show JString where
  show = unJString

instance Level3 JavaProject Folder File where
  level3 = JavaProject

instance Level3 Folder Folder File where
  level3 = Folder

instance Level2 File FileVisibility Class Function where
  level2 name _ classes functions
    | null functions = File name classes
    | otherwise      = File name ((level1 "Utils" l1VisP [] functions) : classes) -- TODO [Brandon Bosman, 11/27/2026]: fix that l1VisP

instance Level2Vis FileVisibility where
  l2VisP = FVDefault
  l2Vis3 = FVDefault

instance Level1 Class ClassVisibility Function JString where
  level1 = Class

instance Level1Vis ClassVisibility where
  l1VisP = CVPublic
  l1Vis3 = CVPackagePrivate
  l1Vis2 = CVPackagePrivate

instance Level0 Function ClassMemberVisibility JString JString JString where
  function nm vis = Function nm vis classLevel
  method = Function

instance Level1Var JString ClassMemberVisibility where
  level1Var nm vis = JString (nm ++ show vis)

instance Level1MemberVis ClassMemberVisibility where
  l1MemberVisP = CMVPublic
  l1MemberVis3 = CMVPackagePrivate
  l1MemberVis2 = CMVPackagePrivate
  l1MemberVis1 = CMVClassPrivate

instance Var JString where
  var = JString

instance Attachment JString where
  instanceLevel = JString ""
  classLevel = JString "static"

instance Body JString JString where
  body = JString . (intercalate "\n") . (map unJString)

instance Statement JString JString JString where
  varDecDef vr vl = JString $ (unJString vr) ++ " = " ++ (unJString vl) ++ ";"
  print str = JString $ "System.out.println(\"" ++ str ++ "\");"
  returnStmt vl = JString $ "return " ++ (unJString vl) ++ ";"

instance VariableValue JString JString where
  valueOf = id

instance NumOp JString where
  x #+ y = JString $ (unJString x) ++ " + " ++ (unJString y)

checkInstance
  :: (Dict (Prog JavaProject Folder File FileVisibility Class ClassVisibility Function JString ClassMemberVisibility JString JString JString JString JString))
checkInstance = Dict
