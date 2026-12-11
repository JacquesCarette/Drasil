module Drasil.SSP.References (
  citations,
  morgenstern1965, chen2005, fredlund1977, karchewski2012, huston2008, li2010,
  sspOriginal
) where

import Language.Drasil
import Language.Drasil.Document

import Data.Drasil.Citations (jnlCGJ, parnasClements1986, hibbeler2004,
  pressureWiki, weightWiki)
import Data.Drasil.People (bKarchewski, brooks, cfLee, dgFredlund, dStolle,
  dyZhu, grChen, henryFrankis, jKrahn, pGuo, pjCleall, qhQian, ssLing, tltZhan,
  yCLi, ymChen, rHuston, hJosephs, nrMorgenstern, vePrice)

citations :: BibRef
citations = [chen2005, parnasClements1986, fredlund1977,
             li2010, karchewski2012, huston2008, morgenstern1965, hibbeler2004,
             sspOriginal, weightWiki, pressureWiki]

chen2005, fredlund1977, li2010, karchewski2012, huston2008,
  morgenstern1965, sspOriginal :: Citation
--See Language.Drasil.People for all person constructors
chen2005 = cArticle [qhQian, dyZhu, cfLee, grChen]
  "A concise algorithm for computing the factor of safety using the morgenstern price method"
  jnlCGJ 2005 [month Feb, volume 42, number 1, pages [272..278]]
  "chen2005"

fredlund1977 = cArticle [dgFredlund, jKrahn]
  "Comparison of slope stability methods of analysis"
  jnlCGJ 1977 [month Apr, pages [429..439], volume 14, number 3]
  "fredlund1977"

li2010 = cArticle [yCLi, ymChen, tltZhan, ssLing, pjCleall]
  ("An efficient approach for locating the critical slip surface in" <>
  " slope stability analyses using a real-coded genetic algorithm")
  jnlCGJ 2010 [month Jun, pages [806..820], volume 47, number 7]
  "li2010"

karchewski2012 = cInProceedings [bKarchewski, pGuo, dStolle]
  "Influence of inherent anisotropy of soil strength on limit equilibrium slope stability analysis"
  "Proceedings of the 65th annual Canadian GeoTechnical Conference" 2012
  [address "Winnipeg, MB, Canada", organization "Canadian Geotechnical Society"]
  "karchewski2012"

huston2008 = cBookA [rHuston, hJosephs] "Practical stress analysis in engineering design"
  "CRC Press" 2008 [edition 3] "huston2008"

morgenstern1965 = cArticle [nrMorgenstern, vePrice]
  "The analysis of the stability of general slip surfaces"
  "Géotechnique" 1965 [month Jan, pages [79..93], number 15]
  "morgenstern1965"

-- | The original, manually created version of SSP.
sspOriginal = cMisc
  [ author [henryFrankis, brooks]
  , title "Software Requirements Specification for SSP: Slope Stability Analysis Program"
  , howPublishedU "https://github.com/smiths/caseStudies/blob/master/CaseStudies/ssp"
  ]
  "sspOriginal"
