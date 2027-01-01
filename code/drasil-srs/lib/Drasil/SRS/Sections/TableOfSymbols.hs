-- | Standard code to make a table of symbols.
module Drasil.SRS.Sections.TableOfSymbols (table, symbTableRef, tsymb, tsymb', tsymb'', tsContents) where

-- Generic Haskell
import Control.Lens (view)
import Data.List (nub, (\\))
import Data.String (fromString)
import Text.PrettyPrint.HughesPJ (text, render, vcat, (<+>)) -- FIXME

-- Generic Drasil
import Language.Drasil
import Language.Drasil.Document hiding (Manual, Verb) -- Both name conflicts.
import Drasil.Database (HasUID(..))
import Data.List.Extras (mkTable)

-- Vocabulary
import Drasil.Metadata.Documentation (symbol_, description, tOfSymb)
import Drasil.Metadata.Concepts.Math (unit_)

-- other docLang
import Drasil.SRS.DocumentLanguage.Units (toSentence) -- suspicious
import Drasil.SRS.DocumentLanguage.Core (Literature(..), TConvention(..), TSIntro(..), LFunc(..), RefTab(..))
import Drasil.SRS.Sections.ReferenceMaterial (refSecContents)

--Removed SymbolForm Constraint
-- | Table of Symbols creation function. Takes in a 'Stage', 'Symbol's, and something that turns
-- the symbols into a 'Sentence'. Filters non-symbol chunks and checks for duplicate symbol error.
table :: (Quantity s, MayHaveUnit s) => Stage -> [s] -> (s -> Sentence) -> LabelledContent
table _ [] _ = mkRawLC (Para []) symbTableRef
table st ls f
    |noDuplicate = mkRawLC (Table [atStart symbol_, atStart description, atStart' unit_]
      (mkTable [symbolS . (`symbol` st), f, toSentence] filteredChunks)
      (titleize' tOfSymb) True) symbTableRef
    | otherwise = error errorMessage
    where
        filteredChunks = filter (`hasStageSymbol` st) ls
        symbolsCol     = (`symbol` st) <$> filteredChunks
        uidCol         = view uid <$> filteredChunks
        symUidPair     = zip symbolsCol uidCol
        symDuplicates  = nub (symbolsCol \\ nub symbolsCol)
        noDuplicate    = null symDuplicates
        -- If there are duplicates then the following will extract the UID's of duplicates symbols
        extractPairs symb = filter (\x -> fst x == symb) symUidPair
        extractUid  = fmap snd
        extractUidFromPairs = text . show . extractUid . extractPairs
        errSymUidDuplicates = vcat $ (\symb ->
          extractUidFromPairs symb <+> text "all have the same symbol") <$> symDuplicates
        errorMessage = "Same symbols for different quantities found: " <> render errSymUidDuplicates

-- | Makes a reference to the Table of Symbols.
symbTableRef :: Reference
symbTableRef = makeTabRef "ToS"

----- Table of symbols section helper functions -----

-- | Table of symbols constructor.
tsymb, tsymb' :: [TSIntro] -> RefTab
-- | Default is term and given introduction.
tsymb = TSymb
-- | Similar to 'tsymb', but has a default Defn for the LFunc type. Still has a given introduction.
tsymb' = TSymb' Defn

-- | Table of symbols constructor. Takes a custom function and introduction.
tsymb'' :: [TSIntro] -> LFunc -> RefTab
tsymb'' intro lfunc = TSymb' lfunc intro

-- | Table of symbols section contents. Takes the introduction, then the table
-- it introduces. Used by 'mkRefSec'.
tsContents :: [TSIntro] -> LabelledContent -> [Contents]
tsContents x tbl = refSecContents [symbol_] tsI x tbl
  where
    tsI :: TSIntro -> Sentence
    tsI (TypogConvention ts) = typogConvention ts
    tsI SymbOrder = "The symbols are listed in alphabetical order."
    tsI (SymbConvention ls) = symbConvention ls
    tsI TSPurpose = "The symbols used in this document are summarized in the" +:+
      namedRef tbl (titleize' tOfSymb) +:+. "along with their units"
    tsI VectorUnits = "For vector quantities, the units shown are for each component of the vector."

-- | Typographic convention writer. Translates a list of typographic conventions ('TConvention's)
-- to a 'Sentence'.
typogConvention :: [TConvention] -> Sentence
typogConvention [] = error "No arguments given for typographic conventions"
typogConvention ts = "Throughout the document," +:+. foldlList Comma List (tcon <$> ts)
  where tcon :: TConvention -> Sentence
        tcon (Vector emph) = "symbols in " <> fromString (show emph) <>
                             " will represent vectors, and scalars otherwise"
        tcon (Verb s) = s

-- | Symbolic convention writer.
symbConvention :: [Literature] -> Sentence
symbConvention [] = error "Attempting to reference no literature for SymbConvention"
symbConvention scs = "The choice of symbols was made to be consistent with the" +:+.
                      makeSentence (scon <$> scs)
  where makeSentence [x,y] = x +:+ "and with" +:+ y
        makeSentence xs    = foldlList Comma List xs
        scon (Lit x)       = phrase x +:+ "literature"
        scon (Doc x)       = "existing documentation for" +:+ phrase x
        scon (Doc' x)      = "existing documentation for" +:+ plural x
        scon (Manual x)    = "that used in the" +:+ phrase x +:+ "manual"
