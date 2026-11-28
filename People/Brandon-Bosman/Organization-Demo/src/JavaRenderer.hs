module JavaRenderer where

import Interface
import Data.Constraint (Dict(..))
import Prettyprinter

data JavaProject = JavaProject
  { projName  :: String
  , projFolders   :: [Folder]
  , projFiles :: [File]
  }

instance Pretty JavaProject where
  pretty (JavaProject {projName, projFolders, projFiles}) =
    vsepBlank
      [ pretty "Project" <+> pretty projName
      , section (pretty "Folders:") projFolders
      , section (pretty "Files:") projFiles
      ]

data Folder = Folder
  { fdrName    :: String
  , subFolders :: [Folder]
  , files      :: [File]
  }

instance Pretty Folder where
  pretty (Folder {fdrName, subFolders, files}) =
    block (pretty "Folder" <+> pretty fdrName)
      [ vsepBlank
        [ section (pretty "Sub-Folders:") subFolders
        , section (pretty "Files:") files
        ]
      ]

data File = File
  { flName    :: String
  , classes   :: [Class]
  }

instance Pretty File where
  pretty (File {flName, classes}) =
    block (pretty "File" <+> pretty flName)
      [ section (pretty "Classes:") classes
      ]

data FileVisibility = FVDefault

instance Pretty FileVisibility where
  pretty _ = emptyDoc

data Class = Class
  { cName     :: String
  , cVis      :: ClassVisibility
  , variables :: [JDoc]
  , methods   :: [Function]
  }

instance Pretty Class where
  pretty (Class {cName, cVis, variables, methods}) =
    block (pretty cVis <+?> pretty "class" <+> pretty cName)
      [ section (pretty "Variables:") variables
      , section (pretty "Methods:") methods
      ]

data ClassVisibility = CVPublic | CVPackagePrivate

instance Pretty ClassVisibility where
  pretty CVPublic = pretty "public"
  pretty CVPackagePrivate = emptyDoc

data Function = Function
  { fName      :: String
  , fVis       :: ClassMemberVisibility
  , attachment :: JDoc
  , parameters :: [JDoc]
  , body       :: JDoc
  }

instance Pretty Function where
  pretty (Function {fName, fVis, attachment, parameters, body=bod}) =
    block (pretty fVis <+?> pretty attachment <+?> pretty "function" <+> pretty fName <> parens (cat (punctuate (comma <> space) (map pretty parameters))))
      [ pretty bod
      ]

data ClassMemberVisibility =
    CMVPublic
  | CMVProtected -- Nothing maps to this...
  | CMVPackagePrivate
  | CMVClassPrivate

instance Pretty ClassMemberVisibility where
  pretty CMVPublic = pretty "public"
  pretty CMVProtected = pretty "protected"
  pretty CMVPackagePrivate = emptyDoc
  pretty CMVClassPrivate = pretty "private"

newtype JDoc = JDoc {unJDoc :: Doc ()}

instance Pretty JDoc where
  pretty = unAnnotate . unJDoc

instance Level3 JavaProject Folder File where
  level3 = JavaProject

instance Level3 Folder Folder File where
  level3 = Folder

instance Level2 File FileVisibility Class Function where
  level2 name _ classes functions
    | null functions = File name classes
    | otherwise      = File name (level1 "Utils" l1VisP [] functions : classes) -- TODO [Brandon Bosman, 11/27/2026]: fix that l1VisP

instance Level2Vis FileVisibility where
  l2VisP = FVDefault
  l2Vis3 = FVDefault

instance Level1 Class ClassVisibility Function JDoc where
  level1 = Class

instance Level1Vis ClassVisibility where
  l1VisP = CVPublic
  l1Vis3 = CVPackagePrivate
  l1Vis2 = CVPackagePrivate

instance Level0 Function ClassMemberVisibility JDoc JDoc JDoc where
  function nm vis = Function nm vis classLevel
  method = Function

instance Level1Var JDoc ClassMemberVisibility where
  level1Var nm vis = JDoc (pretty vis <+?> pretty nm <> semi)

instance Level1MemberVis ClassMemberVisibility where
  l1MemberVisP = CMVPublic
  l1MemberVis3 = CMVPackagePrivate
  l1MemberVis2 = CMVPackagePrivate
  l1MemberVis1 = CMVClassPrivate

instance Var JDoc where
  var = JDoc . pretty

instance Attachment JDoc where
  instanceLevel = JDoc emptyDoc
  classLevel = JDoc $ pretty "static"

instance Body JDoc JDoc where
  body = JDoc . vsep . map pretty

instance Statement JDoc JDoc JDoc where
  varDecDef vr vl = JDoc $ pretty vr <+> equals <+> pretty vl <> semi
  print str = JDoc $ pretty "System.out.println(\"" <> pretty str <> pretty "\");"
  returnStmt vl = JDoc $ pretty "return" <+> pretty vl <> semi

instance VariableValue JDoc JDoc where
  valueOf = id

instance NumOp JDoc where
  x #+ y = JDoc $ pretty x <+> pretty "+" <+> pretty y

checkInstance
  :: (Dict (Prog JavaProject Folder File FileVisibility Class ClassVisibility Function JDoc ClassMemberVisibility JDoc JDoc JDoc JDoc JDoc))
checkInstance = Dict

-- Pretty-printer helpers


block :: Doc ann -> [Doc ann] -> Doc ann
block header [] =
  vsep [header <+> lbrace, rbrace]
block header contents =
  vsep
    [ header <+> lbrace
     , indent 2 (vsep contents)
     , rbrace
     ]

appendSpaceIfNonEmpty :: String -> String
appendSpaceIfNonEmpty "" = ""
appendSpaceIfNonEmpty s = s ++ " "

(<+?>) :: Doc ann -> Doc ann -> Doc ann
x <+?> y
  | null (show x) || null (show y) = x <> y
  | otherwise                      = x <+> y

section :: (Pretty a) => Doc ann -> [a] -> Doc ann
section heading [] = heading
section heading xs =
  vsep
    [ heading
    , indent 2 (vsep (map pretty xs))
    ]

vsepBlank :: [Doc ann] -> Doc ann
vsepBlank = concatWith (\x y -> x <> hardline <> hardline <> y)
