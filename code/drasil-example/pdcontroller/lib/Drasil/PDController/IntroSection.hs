module Drasil.PDController.IntroSection (
  introPara, introPurposeOfDoc, introUserChar1, introUserChar2,
  introscopeOfReq, scope
) where

import Language.Drasil
import Language.Drasil.Document
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Language.Drasil.Development as D
import qualified Language.Drasil.Sentence.Combinators as S

import Drasil.PDController.Concepts
import Drasil.PDController.References (pdControllerOriginal)

introPara, introPurposeOfDoc, introscopeOfReq :: Sentence
introPara = foldlSent [
  "Automatic process control with a controller (" <>
  foldOpts (short <$> [proportionalCI, piCI, pdControllerCI, pidCI]) <>
  ") is used in a variety of applications such as thermostats, automobile",
  "cruise-control, etc. The gains" `S.ofA` "controller in an application" +:+.
  "must be tuned before the controller is ready for production",
  "Therefore, a simulation" `S.ofThe` phrase pidC, "with a",
  phrase secondOrderSystem,
  "is created in this project based" `S.onThe` "original, manually created version of" +:+
  "PD Controller" +:+ refS pdControllerOriginal,
  "that can be used to tune the gain constants"]

introscopeOfReq
  = foldlSent_
      [D.toSent (phraseNP (a_ pidCL)),
       "with three subsystems, namely:" +:+.
          foldlList Comma List (D.toSent . phraseNP . a_
           <$> [pidC, summingPt, powerPlant]),
       "Only the Proportional and Derivative controllers" `S.are` "used in this software;" +:+.
       ("the Integral controller" `S.is` "beyond the scope of this project"),
       "Additionally, this software" `S.is` "intended to aid with the manual",
       "tuning" `S.ofThe` phrase pidC]

scope :: Sentence
scope = foldlSent_ [D.toSent (phraseNP (a_ pidCL)),
  "with three subsystems, namely:" +:+
  foldlList Comma List (D.toSent . phraseNP . a_
  <$> [pidC, summingPt, powerPlant])]

introPurposeOfDoc
  = foldlSent
      ["The purpose of this document" `S.is` "to capture all the necessary",
       "information including assumptions, data definitions, constraints,",
       "models, and requirements to facilitate an unambiguous development"
       `S.ofThe` phrase pidC, "software and test procedures"]

introUserChar1, introUserChar2 :: [Sentence]
introUserChar1
  = ["control systems (control theory and controllers) at the fourth-year undergraduate level"]
introUserChar2
  = ["engineering mathematics at a second-year undergraduate level"]
