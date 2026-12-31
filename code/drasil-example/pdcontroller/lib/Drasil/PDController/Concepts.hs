module Drasil.PDController.Concepts (
  acronyms, termDefs, processError,
  controlVariable, propControl, derControl,
  pdControllerCI, proportionalCI, pidC, piCI, pidCI, pidCL,
  ccDampingCoeff, ccStiffCoeff, ccFrequencyDomain, ccLaplaceTransform, ccTransferFxn,
  secondOrderSystem, summingPt, powerPlant
) where

import Language.Drasil (commonIdea, cn', nounPhraseSP, pn, CI, ConceptChunk,
  cncpt''')
import Drasil.Database (mkUid)

acronyms :: [CI]
acronyms = [pdControllerCI, proportionalCI, piCI, pidCI]

pdControllerCI, proportionalCI, piCI, pidCI :: CI
pdControllerCI  = commonIdea (mkUid "pdControllerCI")  (pn "proportional derivative")          "PD"            []
proportionalCI  = commonIdea (mkUid "proportionalCI")  (pn "proportional")                     "P"             []
piCI            = commonIdea (mkUid "piCI")            (pn "proportional integral")            "PI"            []
pidCI           = commonIdea (mkUid "pidCI")           (pn "proportional integral derivative") "PID"           []

pidC, pidCL, summingPt, powerPlant, secondOrderSystem, processError,
      propControl, derControl, ccFrequencyDomain, ccTimeDomain,
      ccLaplaceTransform, controlVariable, ccTransferFxn, ccDampingCoeff, ccStiffCoeff :: ConceptChunk
pidCL
  = cncpt''' (mkUid "pdCtrlLoop") (nounPhraseSP "PD Control Loop")
    ("Closed-Loop control system with PD Controller, Summing Point and Power Plant")

pidC
  = cncpt''' (mkUid "pdController") (nounPhraseSP "PD Controller")
        "Proportional-Derivative Controller"

summingPt
  = cncpt''' (mkUid "summingPoint") (nounPhraseSP "Summing Point") ("Control block where " <>
        "the difference between the Set-Point and the Process Variable " <>
        "is computed")

powerPlant
  = cncpt''' (mkUid "powerPlant") (nounPhraseSP "Power Plant")
      "A second order system to be controlled"

secondOrderSystem
  = cncpt''' (mkUid "secondOrderSystem") (nounPhraseSP "Second Order System")
      ("A system whose input-output relationship is denoted by a second-order "
         <> "differential equation")

processError
  = cncpt''' (mkUid "processError") (nounPhraseSP "Process Error")
      ("Input to the PID controller. Process Error is the difference between the "
         <> "Set-Point and the Process Variable")

controlVariable
  = cncpt''' (mkUid "controlVariable") (nounPhraseSP "Control Variable")
      "The Control Variable is the output of the PD controller"

propControl
  = cncpt''' (mkUid "propControl") (nounPhraseSP "Proportional control")
      ("A linear feedback control system where correction is applied to the controlled " <>
      "variable which is proportional to the difference between desired and measured values")

derControl
  = cncpt''' (mkUid "derControl") (nounPhraseSP "Derivative control")
      ("Monitors the rate of change of the error signal and contributes a component " <>
      "of the output signal (proportional to a derivative of the error signal)")

ccFrequencyDomain
  = cncpt''' (mkUid "frequencyDomain") (nounPhraseSP "frequency domain")
      "The analysis of mathematical functions in terms of frequency, instead of time"

ccTimeDomain
  = cncpt''' (mkUid "timeDomain") (nounPhraseSP "time domain")
      "The analysis of mathematical functions in terms of time"

ccLaplaceTransform
  = cncpt''' (mkUid "laplaceTransform") (cn' "Laplace transform")
      ("An integral transform that converts a function of a real variable t " <>
         "(often time) to a function of a complex variable s (complex frequency)")

ccTransferFxn
  = cncpt''' (mkUid "transferFxn") (nounPhraseSP "Transfer Function")
      ("The Transfer Function of a system is the ratio of the output to the input"
         <> " functions in the frequency domain")

ccDampingCoeff
  = cncpt''' (mkUid "dampingCoeff") (nounPhraseSP "Damping Coefficient")
      "Quantity that characterizes a second order system's oscillatory response"

ccStiffCoeff
  = cncpt''' (mkUid "ccStiffnessCoeff") (nounPhraseSP "Stiffness coefficient")
      "Quantity that characterizes a spring's stiffness"

termDefs :: [ConceptChunk]
termDefs
  = [pidC, pidCL, summingPt, powerPlant, secondOrderSystem, processError,
     propControl, derControl, ccFrequencyDomain, ccTimeDomain,
     controlVariable, ccTransferFxn, ccDampingCoeff, ccStiffCoeff]
