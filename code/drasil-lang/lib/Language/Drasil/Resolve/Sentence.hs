-- | Resolve all chunks out of a Sentence
module Language.Drasil.Resolve.Sentence (resolve, RSentence(..)) where

import Control.Lens ((^.))

import Drasil.Database (UIDRef, raw, findOrErr, unhideOrErr, IsChunk, ChunkDB)

import qualified Language.Drasil.Sentence as S
import Language.Drasil.Chunk.NamedIdea (NamedIdea(term), Idea(getA))
import Language.Drasil.Document.Labels (LblType(..), HasRefAddress(..))
import Language.Drasil.Document.ShortName (HasShortName(..))
import Language.Drasil.ModelExpr.Lang (ModelExprF)
import Language.Drasil.NaturalLanguage.English.NounPhrase (NP)
import Language.Drasil.Nugget.Stages (Stage)
import Language.Drasil.Nugget.Symbol (Symbol)
import Language.Drasil.Resolve (lookupC, toSymbol)
import Language.Drasil.Sentence (SentenceStyle(..), TermCapitalization(..), RefInfo(..))
import Language.Drasil.UnitLang (USymb)

-- * local data type of 'resolved sentence' that contains no chunks
infixr 5 :+:
data RSentence where
  -- tooltip
  TT    :: TermCapitalization -> NP -> RSentence -> RSentence
  -- term, singular and plural
  TrmS  :: TermCapitalization -> NP -> RSentence
  TrmP  :: TermCapitalization -> NP -> RSentence

  Sy    :: USymb -> RSentence
  NP    :: NP -> RSentence
  S     :: String -> RSentence
  P     :: Symbol -> RSentence
  SyCh  :: (Stage -> Symbol) -> RSentence
  E     :: (Stage -> ModelExprF Symbol) -> RSentence
  Ref   :: RSentence -> Maybe RSentence -> LblType -> RefInfo -> RSentence
  Quote :: RSentence -> RSentence
  Percent :: RSentence
  (:+:) :: RSentence -> RSentence -> RSentence
  EmptyS :: RSentence

-- * Main Function

resolve :: ChunkDB -> S.Sentence -> RSentence
resolve cdb (a S.:+: b)   = resolve cdb a :+: resolve cdb b
resolve cdb (S.SyCh s)    = SyCh $ \ stg -> lookupC cdb stg $ raw $ S.fromSyRef s
resolve _  (S.S s)        = S s
resolve _  (S.Sy s)       = Sy s
resolve _  (S.NP s)       = NP s
resolve _  S.Percent      = Percent
resolve _  (S.P s)        = P s
resolve cdb (S.Ch (S.TermRef ShortStyle caps s))  =
  let (tooltip, shortSent) = lookupS cdb s
  in TT caps tooltip shortSent
resolve cdb (S.Ch (S.TermRef TermStyle caps s)) = TrmS caps (unhideOrErr s cdb ^. term)
resolve cdb (S.Ch (S.TermRef PluralTerm caps s)) = TrmP caps (unhideOrErr s cdb ^. term)
resolve cdb (S.Ref (S.RC u dName notes)) = specRef cdb u dName notes
resolve cdb (S.Quote s)     = Quote $ resolve cdb s
resolve _    S.EmptyS       = EmptyS
resolve cdb (S.E e)         = E $ \ stg -> toSymbol cdb stg e

-- * Helpers

specRef :: forall t. (IsChunk t, HasRefAddress t, HasShortName t) =>
  ChunkDB -> UIDRef t -> S.Sentence -> RefInfo -> RSentence
specRef cdb u dName = Ref d e (getRefAdd c)
  where
    c = findOrErr (raw u) cdb :: t
    d = resolve cdb $ S.getSentSN $ shortname c
    e = let dd = resolve cdb dName in
        case resolve cdb dName of
        EmptyS -> Nothing
        _      -> Just dd

-- | Look up the tooltip and acronym/abbreviation of a term (falling back to the
-- singular form if there is no abbreviation). Takes a chunk database and a
-- 'UIDRef' associated with the term.
lookupS :: Idea t => ChunkDB -> UIDRef t -> (NP, RSentence)
lookupS cdb c = (tooltip, maybe (NP tooltip) S $ getA ch)
  where
    ch = unhideOrErr c cdb
    tooltip = ch ^. term
