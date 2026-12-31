-- | Helpers for dealing with formatting of Units
module Drasil.SRS.DocumentLanguage.Units (toSentenceUnitless, toSentence) where

import Language.Drasil (Sentence, SentenceF(Sy), usymb, MayHaveUnit(getUnit))

-- TODO: the 'Sy . usymb' pattern should be captured in a smart constructor in drasil-lang
-- TODO: in fact, this should likely be fully abstracted to "printing units"

-- | Get the units, if they exist, and wrap them as a 'Sentence'. Default value is \"--\".
toSentence :: (MayHaveUnit u) => u -> Sentence
toSentence x = maybe "--" (Sy . usymb) (getUnit x)

-- | Similar to 'toSentence', except default value is \"Unitless\".
toSentenceUnitless :: (MayHaveUnit u) => u -> Sentence
toSentenceUnitless x = maybe "Unitless" (Sy . usymb) (getUnit x)
