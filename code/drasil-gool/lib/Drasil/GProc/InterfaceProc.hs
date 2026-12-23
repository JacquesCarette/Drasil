{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE FlexibleContexts #-}

module Drasil.GProc.InterfaceProc (
  -- Typeclasses
  ProcProg, ProgramSym(..), FileSym(..), ModuleSym(..)
  ) where

import Drasil.Shared.InterfaceCommon (Label, VisibilitySym, MethodSym(..),
  IndexTranslator, Array, EmptyStatement, MultiStatement, ValueStatement,
  AssignStatement, Argument, BooleanExpression, CommandLineArgs, DeclStatement,
  CommentStatement, Comparison, ControlStatement, FuncAppStatement, PrintConsole,
  ReadConsole, FileHandling, PrintFile, ReadFile, List, ListStatement, Literal,
  MathConstant, NumericExpression, ParameterSym, Reference, Set, StringStatement,
  ValueExpression, ValueSym, VariableSym, VariableValue, ScopeSym, BinderSym,
  InternalList, TypeSym, TypeElim, TypeString, VariableElim, BodySym, BlockSym)
import Drasil.Shared.State (GS, FS, MS)

-- | Wrapper typeclass that bundles everything essential
-- for generating a procedural program.
class (BodySym bod block, BlockSym block stmt, ValueSym val typ,
  VariableSym var typ, VariableValue var val, ScopeSym scope,
  BinderSym binder typ, InternalList block var val, VisibilitySym vis,
  MethodSym mthd vis param bod var typ, TypeSym typ, TypeElim typ,
  TypeString typ, VariableElim var typ, IndexTranslator val,
  Array var val, EmptyStatement stmt, MultiStatement stmt,
  ValueStatement stmt val, AssignStatement stmt var val, Argument val,
  BooleanExpression val, CommandLineArgs val, CommentStatement stmt,
  Comparison val, ControlStatement bod stmt var val,
  DeclStatement bod stmt var scope val, FuncAppStatement stmt var val,
  PrintConsole stmt val, ReadConsole stmt var, FileHandling stmt var val,
  PrintFile stmt val, ReadFile stmt var val, List val,
  ListStatement stmt val, Literal val typ, MathConstant val,
  NumericExpression val, ParameterSym param var, Reference val, Set val,
  StringStatement stmt var val, ValueExpression var val binder typ,
  VariableValue var val, ModuleSym mod mthd, FileSym file mod,
  ProgramSym prg file)
  => ProcProg prg file mod mthd vis param bod block stmt var scope val binder typ

-- | Class for representing a program.
-- Usually 'ProgData' is used for the representation.
class ProgramSym prg file | prg -> file, file -> prg where
  -- | Given program name, program purpose, and list of files,
  -- Generates a representation of a program.
  prog :: Label -> Label -> [FS file] -> GS prg

-- | Class for representing a file.
class FileSym file mod | file -> mod, mod -> file where
  -- | Given a module, generates a representation of a file.
  -- (Implicit assumption: exactly one module per file)
  fileDoc :: FS mod -> FS file

  -- | Given module description, watermark, list of author names,
  -- date as a String, and file to comment, creates a __documented module__
  -- (i.e. module with a header comment)
  docMod :: String -> String -> [String] -> String -> FS file -> FS file

-- | Class for representing a module.
class ModuleSym mod mthd | mod -> mthd, mthd -> mod where
  -- | Given module name, list of import names, and list of module functions,
  -- generates a representation of a module.
  buildModule :: Label -> [Label] -> [MS mthd] -> FS mod
