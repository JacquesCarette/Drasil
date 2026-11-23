{-# LANGUAGE FunctionalDependencies #-}

module Interface
    ( Prog, Level3(..), Level2(..), Level1(..), Level0(..), ClassVar(..),
      Var(..), Attachment(..), Body(..), Statement(..), Value(..)
    ) where

-- TODO [Brandon Bosman, 11/20/2026]: add visibility management

type Prog l3out l3in l2 l1 l0 var attch val bod stmt =
  ( Level3 l3out l3in l2
  , Level3 l3in l3in l2
  , Level2 l2 l1 l0
  , Level1 l1 l0 var
  , Level0 l0 var attch bod
  , ClassVar var
  , Var var
  , Attachment attch
  , Body bod stmt
  , Statement stmt var val
  , Value val
  )

class Level3 l3out l3in l2 | l3out -> l3in l2 where
  level3 :: String -> [l3in] -> [l2] -> l3out

class Level2 l2 l1 l0 | l2 -> l1 l0 where
  level2 :: String -> [l1] -> [l0] -> l2

class Level1 l1 l0 var | l1 -> l0 var where
  level1 :: String -> [var] -> [l0] -> l1

class Level0 l0 var attch bod | l0 -> var attch bod where
  function :: String -> [var] -> bod -> l0
  method :: String -> attch -> [var] -> bod -> l0

class ClassVar var where
  classVar :: String -> var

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

class Value val where
  arbitraryVal :: String -> val
