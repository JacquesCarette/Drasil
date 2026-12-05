{-# LANGUAGE FunctionalDependencies #-}

module Interface
    ( Prog, Level3(..), Level2(..), Level2Vis(..), Level1(..), Level1Vis(..),
      Level0(..), Level1MemberVis(..), Level1Var(..), Var(..), Attachment(..),
      Body(..), Statement(..), VariableValue(..), NumOp(..)
    ) where

-- Two Level3's allows us to use Level3 for both "outer project" and "folder"
-- since the information needed for both seems to be the same
type Prog l3out l3in l2 l2Vis l1 l1Vis l0 l1Var l1MemberVis var attch val bod stmt =
  ( Level3 l3out l3in l2
  , Level3 l3in l3in l2
  , Level2 l2 l2Vis l1 l0
  , Level2Vis l2Vis
  , Level1 l1 l1Vis l0 l1Var
  , Level1Vis l1Vis
  , Level0 l0 l1MemberVis var attch bod
  , Level1Var l1Var l1MemberVis
  , Level1MemberVis l1MemberVis
  , Var var
  , Attachment attch
  , Body bod stmt
  , Statement stmt var val
  , VariableValue var val
  , NumOp val
  )

-- Usually a project-like thing, AND
-- usually a folder-like thing
class Level3 l3out l3in l2 | l3out -> l3in l2 where
  level3 :: String -> [l3in] -> [l2] -> l3out

-- Usually a file-like thing
class Level2 l2 l2Vis l1 l0 | l2 -> l2Vis l1 l0 where
  level2 :: String -> l2Vis -> [l1] -> [l0] -> l2

class Level2Vis l2Vis where
  l2VisP :: l2Vis
  l2Vis3 :: l2Vis

-- Usually a class-like thing
class Level1 l1 l1Vis l0 l1Var | l1 -> l1Vis l0 l1Var where
  level1 :: String -> l1Vis -> [l1Var] -> [l0] -> l1

class Level1Vis l1Vis where
  l1VisP :: l1Vis
  l1Vis3 :: l1Vis
  l1Vis2 :: l1Vis

-- Usually a function-like thing
class Level0 l0 l0Vis var attch bod | l0 -> l0Vis var attch bod where
  function :: String -> l0Vis -> [var] -> bod -> l0
  method :: String -> l0Vis -> attch -> [var] -> bod -> l0

class Level1Var l1Var l1VarVis | l1Var -> l1VarVis where
  level1Var :: String -> l1VarVis -> l1Var

class Level1MemberVis l1MemberVis where
  l1MemberVisP :: l1MemberVis
  l1MemberVis3 :: l1MemberVis
  l1MemberVis2 :: l1MemberVis
  l1MemberVis1 :: l1MemberVis

-- Normal stuff after this

class Var var where
  var :: String -> var

class Attachment attch where
  instanceLevel :: attch
  classLevel :: attch

class Body bod stmt | bod -> stmt where
  body :: [stmt] -> bod

class Statement stmt var val | stmt -> var val where
  varDecDef :: var -> val -> stmt
  print :: String -> stmt
  returnStmt :: val -> stmt

class VariableValue var val | val -> var where
  valueOf :: var -> val

class NumOp val where
  (#+) :: val -> val -> val
  infixl 5 #+
