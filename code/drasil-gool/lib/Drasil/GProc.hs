-- | re-export smart constructors for external code writing
module Drasil.GProc (Label, GSProgram, Body, FS, MS, VS, Value, NamedArgs,
  ProcProg, ProgramSym(..), FileSym(..), BodySym(..), bodyStatements, oneLiner,
  BlockSym(..), TypeSym(..), BinderSym(..), EmptyStatement(..),
  MultiStatement(..), ValueStatement(..), AssignStatement(..), (&=),
  DeclStatement(..), PrintConsole(..), ReadConsole(..), FileHandling(..),
  PrintFile(..), ReadFile(..), StringStatement(..), FuncAppStatement(..),
  CommentStatement(..), ControlStatement(..), ifNoElse, switchAsIf,
  VariableSym(..), ScopeSym(..), VariableElim(..), listOf, listVar, ValueSym(..),
  Argument(..), Literal(..), MathConstant(..), VariableValue(..),
  CommandLineArgs(..), NumericExpression(..), BooleanExpression(..),
  Comparison(..), ValueExpression(..), funcApp, funcAppNamedArgs, extFuncApp,
  libFuncApp, exists, Reference(..), Array(..), List(..), ListStatement(..),
  InternalList, listSlice, listLast, listIndexExists, at, Set(..),
  NativeVectorType(..), NativeVector(..), VisibilitySym(..), ParameterSym(..),
  MethodSym(..), ModuleSym(..), convType, ProgData(..), FileData(..),
  ModData(..), TypeData(..), VisibilityTag(..), ParamData, CodeType(..),
  GOOLState(..), lensMStoVS, headers, sources, mainMod, initialState,
  onStateValue, onCodeList, unJLC, jlProg, jlName, jlVersion, unMLC, mlProg,
  mlName, mlVersion, LoggingFor(..), LoggingRepr(..),
  -- TODO [Brandon Bosman, 06/09/2026]: Remove these from external interface
  TypeElim(..), TypeString(..)
  ) where

import Drasil.Shared.InterfaceCommon (Label, Body, Value, NamedArgs, BodySym(..),
  bodyStatements, oneLiner, BlockSym(..), TypeSym(..), BinderSym(..),
  EmptyStatement(..), MultiStatement(..), ValueStatement(..),
  AssignStatement(..), (&=), DeclStatement(..), PrintConsole(..),
  ReadConsole(..), FileHandling(..), PrintFile(..), ReadFile(..),
  StringStatement(..), FuncAppStatement(..), CommentStatement(..),
  ControlStatement(..), switchAsIf, ifNoElse, VariableSym(..), extVar,
  VariableElim(..), listOf, listVar, ValueSym(..), Argument(..), Literal(..),
  MathConstant(..), VariableValue(..), CommandLineArgs(..),
  NumericExpression(..), BooleanExpression(..), Comparison(..),
  ValueExpression(..), funcApp, funcAppNamedArgs, extFuncApp, libFuncApp, exists,
  Reference(..), Array(..), List(..), ListStatement(..), InternalList, listSlice,
  listLast, listIndexExists, at, Set(..), NativeVectorType(..), NativeVector(..),
  ScopeSym(..), ParameterSym(..), MethodSym(..), VisibilitySym(..), convType,
  -- TODO [Brandon Bosman, 06/09/2026]: Remove these imports
  TypeElim(..), TypeString(..))
import Drasil.GProc.InterfaceProc (GSProgram, ProcProg, ProgramSym(..),
  FileSym(..), ModuleSym(..))

import Drasil.Shared.AST (FileData(..), ModData(..), ProgData(..), TypeData(..),
  VisibilityTag(..), ParamData)

import Drasil.Shared.CodeType (CodeType(..))

import Drasil.Shared.State (FS, MS, VS, GOOLState(..), lensMStoVS, headers,
  sources, mainMod, initialState)

import Drasil.Shared.Helpers (onStateValue, onCodeList)

import Drasil.GProc.LanguageRenderer.JuliaRenderer (unJLC, jlProg, jlName,
  jlVersion)
import Drasil.GProc.LanguageRenderer.MatlabRenderer (unMLC, mlProg, mlName,
  mlVersion)
import Drasil.Shared.LanguageRenderer.LoggingFor (LoggingFor(..),
  LoggingRepr(..))
