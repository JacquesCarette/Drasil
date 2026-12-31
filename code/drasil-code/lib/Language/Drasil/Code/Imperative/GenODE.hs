module Language.Drasil.Code.Imperative.GenODE (
  chooseODELib
) where

import Control.Monad.State (State, modify)
import Data.String (fromString)

import Language.Drasil (Sentence, (+:+.))

import Drasil.Code.CodeVar (codeName)
import Language.Drasil.Choices (ODE(..))
import Language.Drasil.Code.ExtLibImport (ExtLibState(..),
  genExternalLibraryCall)
import Language.Drasil.Code.Lang (Lang(..))
import Language.Drasil.Chunk.CodeDefinition (odeDef)
import Language.Drasil.Mod (Name, Version)
import Language.Drasil.Data.ODELibPckg (ODELibPckg(..))

-- | Holds the generation information for an ordinary differential equation.
type ODEGenInfo = (Maybe FilePath, [(Name, ExtLibState)], (Name,Version))

-- | Chooses the first 'ODELibPckg' from the list specified by the user that is
-- compatible with the current target 'Lang'.
-- Interprets the ExternalLibrary and ExternalLibraryCall for the selected
-- 'ODELibPckg' by concretizing the ExternalLibraryCall with each of the 'ODEInfo's
-- The internal helper chooseODELib' keeps a read only preference list and a currently considered
-- preference list (which can change), this facilitates the 'firstChoiceODELib' check.
chooseODELib :: Lang -> Maybe ODE -> State [Sentence] ODEGenInfo
chooseODELib _ Nothing = pure (Nothing, [], ("",""))
chooseODELib l (Just ode) = chooseODELib' (odeLib ode) (odeLib ode)
  where chooseODELib' :: [ODELibPckg] -> [ODELibPckg] -> State [Sentence] ODEGenInfo
        chooseODELib' _ [] = error $ "None of the chosen ODE libraries are " <>
          "compatible with " <> show l
        chooseODELib' prefLibList (o:os) = if l `elem` compatibleLangs o
          then do
            modify (++ [firstChoiceODELib prefLibList o])
            pure (libPath o, (\ode' -> (codeName $ odeDef ode',
              genExternalLibraryCall (libSpec o) $ libCall o ode')) <$> odeInfo ode,
                (libName o, libVers o))
          else modify (++ [incompatibleLib l o]) >> chooseODELib' prefLibList os

-- | Defines a design log message based on an incompatibility between the given
-- 'Lang' and chosen 'ODELibPckg'.
incompatibleLib :: Lang -> ODELibPckg -> Sentence
incompatibleLib lng lib = "Language " <> (fromString $ show lng) <> " is not " <>
  "compatible with chosen library " <> (fromString $ libName lib) <> ", trying next choice."

-- | Defines a design log message if the first choice ODE Library, which is the head of
-- the preference list that the user selected, is compatible with the given 'Lang'.
firstChoiceODELib :: [ODELibPckg] -> ODELibPckg -> Sentence
firstChoiceODELib [] _ = error "IMPOSSIBLE: list of ODE library choices empty"
firstChoiceODELib (prefer : _) olp =  if libName prefer == libName olp  then
  "Successfully selected first choice ODE Library package" +:+. fromString (libName olp)
  else "ODE Library package selected as" +:+. fromString (libName olp)
