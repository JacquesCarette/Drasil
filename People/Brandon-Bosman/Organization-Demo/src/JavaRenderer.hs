{-# LANGUAGE FunctionalDependencies #-}

module JavaRenderer where

import Interface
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

data Class = Class
  { cName     :: String
  , variables :: [JString]
  , methods   :: [Function]
  }

instance Show Class where
  show (Class {cName, variables, methods}) = unlines $
    [ "Class " ++ cName ++ "{"
    , ""
    , "Variables: " ++ intercalate (", ") (map unJString variables)
    , "Methods:"
    , intercalate "\n" (map show methods)
    , "}"
    ]

data Function = Function
  { fName      :: String
  , attachment :: JString
  , parameters :: [JString]
  , body      :: JString
  }
  deriving (Show)

newtype JString = JString {unJString :: String}

instance Show JString where
  show = unJString

instance Level3 JavaProject Folder File where
  level3 = JavaProject

instance Level3 Folder Folder File where
  level3 = Folder

instance Level2 File Class Function where
  level2 name classes functions
    | null functions = File name classes
    | otherwise      = File name ((level1 "Utils" [] functions) : classes)

instance Level1 Class Function JString where
  level1 = Class

instance Level0 Function JString JString JString where
  function nm = Function nm classLevel
  method = Function

instance ClassVar JString where
  classVar = JString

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

instance Value JString where
  arbitraryVal = JString
