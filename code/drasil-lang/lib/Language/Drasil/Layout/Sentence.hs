-- | Defines helpers for printing 'Sentence's.
module Language.Drasil.Layout.Sentence (spec) where

import Control.Lens ((^.))
import Data.List.Extras (containsNoneOf, foldle1)
import Data.String.Extras (numList)

import Drasil.Database (ChunkDB)
import Drasil.NaturalLanguage.English.NounPhrase.Core (NPStructG(SC, PC, (:-!:), (:+!:)))

import Language.Drasil.Sentence (Sentence, TermCapitalization(..), RefInfo(..))
import Language.Drasil.NaturalLanguage.English.NounPhrase (
  NP, NounPhrase(..), atStartNP, atStartNP', titleizeNP, titleizeNP', NPStruct)
import Language.Drasil.Sentence.Fold (SepType(..), FoldType(..))
import Language.Drasil.Document.Labels (IRefProg(..), LblType(..))
import qualified Drasil.Document.Layout.Internal as P
import Language.Drasil.Layout.Options (LayoutOptions, stg)
import Language.Drasil.Layout.ModelExpr (modelExpr')
import Language.Drasil.Layout.Symbol (symbol)
import Language.Drasil.Layout.Units (pUnit)
import Language.Drasil.Resolve.Sentence (resolve, RSentence(..))

-- * Main Functions

-- | Layout a 'Sentence' (first resolve, then actual layout)
spec :: ChunkDB -> LayoutOptions -> Sentence -> P.Spec
spec cdb lo s = layout lo (resolve cdb s)

-- | Layout a resolved sentence
layout :: LayoutOptions -> RSentence -> P.Spec
  -- make sure these optimizations are clear
layout lo (EmptyS :+: b)          = layout lo b
layout lo (a :+: EmptyS)          = layout lo a
layout lo (a :+: b)               = layout lo a P.:+: layout lo b
layout _  (S s)                   = either error P.S $ s `containsNoneOf` invalidChars
  where invalidChars = ['<', '>', '\"', '&', '$', '%', '&', '~', '^', '\\', '{', '}']
layout _  (Sy s)                  = P.E $ pUnit s
layout _  (NP np)                 = lnp $ phraseNP np
layout _  Percent                 = P.E $ P.MO P.Perc
layout _  (P s)                   = P.E $ symbol s
layout lo (SyCh s)                = P.E $ symbol (s (lo ^. stg))
-- First term is the tooltip, second term is the rendered short form
layout lo (TT caps tt ss)         =
  P.Tooltip (lnp $ resolveCapT caps tt) (layout lo ss)
layout _  (TrmS caps s)           = lnp $ lookupT s caps
layout _  (TrmP caps s)           = lnp $ lookupP s caps
layout lo (Ref sn dn ra notes)    = ref lo sn dn ra notes
layout lo (Quote q)               = P.Quote $ layout lo q
layout _  EmptyS                  = P.EmptyS
layout lo (E e)                   = P.E $ modelExpr' lo (e (lo ^. stg))

-- * Helpers; copied from Sentence or Sentence.Fold
-- TODO: deal with this duplication once Sentence and RSentence are re-joined

(+:+) :: RSentence -> RSentence -> RSentence
EmptyS +:+ b = b
a +:+ EmptyS = a
a +:+ b = a :+: S " " :+: b

-- | Inserts a String between two Sentences
sentHelper :: String -> RSentence -> RSentence -> RSentence
sentHelper inStr a b = a +:+ S inStr +:+ b

-- | Separator type helper function to foldlList - not exported.
sep :: SepType -> (RSentence -> RSentence -> RSentence)
sep Comma   = sC
sep SemiCol = \a b -> a :+: S ";" +:+ b

-- | Helper for concatenating two 'Sentence's with a comma and space between them.
sC :: RSentence -> RSentence -> RSentence
a `sC` b = a :+: S "," +:+ b

-- | Ending type helper functions to foldlList - not exported.
end :: FoldType -> (RSentence -> RSentence -> RSentence)
end List    = sentHelper "and"
end Options = sentHelper "or"

-- | Creates a list of elements separated by a "separator", ending with "and" or "or".
foldlList :: SepType -> FoldType -> [RSentence] -> RSentence
foldlList _ _ []     = EmptyS
foldlList _ f [a, b] = end f a b
foldlList s f lst    = foldle1 (sep s) (\a b -> end f (sep s a EmptyS) b) lst

-- | Parses a list of integers into a nice sentence (ie. S "1, 4-7, and 13").
foldNums :: String -> [Int] -> RSentence
foldNums s x = foldlList Comma List $ S <$> numList s x

-- | adds parens around an RSentence
paren :: RSentence -> RSentence
paren x = S "(" :+: x :+: S ")"

-- | Layout an NP
lnp :: NPStruct -> P.Spec
lnp (SC s) = P.S s
lnp (s1 :-!: s2) = lnp s1 P.:+: lnp s2
lnp (s1 :+!: s2) = lnp s1 P.:+: (P.S " " P.:+: lnp s2)
lnp (PC s) = P.E $ symbol s

-- | Render a chunk reference. Displays the given name, or a default one if it
-- is empty.
ref :: LayoutOptions -> RSentence -> Maybe RSentence -> LblType -> RefInfo -> P.Spec
ref lo sn dName refa notes = case refa of
    RP rp ra    -> P.Ref P.Internal ra $ defTo $ layout lo $ renderShortName rp sn
    Citation ra -> P.Ref (P.Cite2 $ layout lo $ renderCitInfo notes) ra $ layout lo $ S ra
    URI ra      -> P.Ref P.External ra $ defTo $ layout lo sn
  where
    defTo :: P.Spec -> P.Spec
    defTo d = maybe d (layout lo) dName

renderShortName :: IRefProg -> RSentence -> RSentence
renderShortName (RConcat a b) sn = renderShortName a sn :+: renderShortName b sn
renderShortName (RS s)        _  = S s
renderShortName Name          sn = sn

-- | Renders citation information.
renderCitInfo :: RefInfo -> RSentence
renderCitInfo  None          = EmptyS
renderCitInfo (RefNote   rn) = paren (S rn)
renderCitInfo (Equation [x]) = paren (S "Eq." +:+ S (show x))
renderCitInfo (Equation  i ) = paren (S "Eqs." +:+ foldNums "-" i)
renderCitInfo (Page     [x]) = paren (S "pg." +:+ S (show x))
renderCitInfo (Page      i ) = paren (S "pp." +:+ foldNums "-" i)

-- | Look up a term given a chunk database and a 'UIDRef' associated with the term.
-- Also specifies capitalization
lookupT :: NP -> TermCapitalization -> NPStruct
lookupT c tCap = resolveCapT tCap c

-- | Get the right function for capitalizing a 'NP' based on its
-- 'TermCapitalization'. Singular case.
resolveCapT :: TermCapitalization -> (NP -> NPStruct)
resolveCapT NoCap = phraseNP
resolveCapT CapF = atStartNP
resolveCapT CapW = titleizeNP

lookupP :: NP -> TermCapitalization -> NPStruct
lookupP c pCap = resolveCapP pCap c
  where
    -- | Get the right function for capitalizing a 'NP' based on its
    -- 'TermCapitalization'. Plural case.
    resolveCapP :: TermCapitalization -> (NP -> NPStruct)
    resolveCapP NoCap = pluralNP
    resolveCapP CapF = atStartNP'
    resolveCapP CapW = titleizeNP'
