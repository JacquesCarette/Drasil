-- | Defines an enumerated type of target languages for code generation.
module Language.Drasil.Code.Lang (
  Lang(..), langName, langVersion, langInvalidOS
) where

import Drasil.GOOL (pyName, pyVersion, jName, jVersion, csName, csVersion,
  cppName, cppVersion, swiftName, swiftVersion)
import Drasil.GProc (jlName, jlVersion, mlName, mlVersion)

-- | Various OO languages where code may be generated.
data Lang = Cpp
          | CSharp
          | Java
          | Python
          | Swift
          | Julia
          | Matlab
          deriving (Eq, Show)

-- | Human-readable name for a target language.
langName :: Lang -> String
langName Python = pyName
langName Java   = jName
langName CSharp = csName
langName Cpp    = cppName
langName Swift  = swiftName
langName Julia  = jlName
langName Matlab = mlName

-- | Minimum or target version string for a target language.
langVersion :: Lang -> String
langVersion Python = pyVersion
langVersion Java   = jVersion
langVersion CSharp = csVersion
langVersion Cpp    = cppVersion
langVersion Swift  = swiftVersion
langVersion Julia  = jlVersion
langVersion Matlab = mlVersion

-- | Description of unsupported operating systems for a target language, if any.
langInvalidOS :: Lang -> Maybe String
langInvalidOS CSharp = Just "All OS's except Windows"
langInvalidOS _      = Nothing
