-- | Contains Sentences and helpers functions.
module Language.Drasil.Sentence (
  -- * Types
  -- ** Sentence
  Sentence(..),
  -- ** Context Types
  SentenceStyle(..), RefInfo(..), TermCapitalization(..),
  TermRef(..), RefCh(..),
  -- ** Short Names
  ShortName, HasShortName(..), shortname', getSentSN,
  -- * Functions
  (+:+), (+:+.), (+:), (!.), capSent, ch, eS, eS', sC, sDash, sParen,
  sentencePlural, sentenceShort,
  sentenceTerm, sentenceTermCapW, sentenceShortCapW,
  sdep, ideaDeps, lnames,
  -- * Accessors
  fromSyRef
) where

import Data.Char (toUpper)

import Drasil.Database (HasChunkRefs(..), UID, IsChunk, IsChunk, UIDRef,
  hide, raw)

import Language.Drasil.Chunk.NamedIdea (NamedIdea, Idea, IdeaUIDRef(..))
import Language.Drasil.Document.Labels (HasRefAddress)
import Language.Drasil.ExprClasses (Express(express))
import Language.Drasil.ModelExpr.Lang (ModelExpr)
import Language.Drasil.ModelExpr.Extract (meDep)
import Language.Drasil.NaturalLanguage.English.NounPhrase (NP)
import Language.Drasil.Nugget.Space (HasSpace)
import Language.Drasil.Nugget.Stages (Stage)
import Language.Drasil.Nugget.Symbol (HasSymbol, Symbol)
import Language.Drasil.UnitLang (USymb)

import qualified Data.Set as Set
import Data.String (IsString (..))

-- | Used in 'TermRef' to determine the state of a term
-- (can record whether something is in plural form, a singular term, or in short form).
data SentenceStyle t where
  PluralTerm :: NamedIdea t => SentenceStyle t
  TermStyle  :: NamedIdea t => SentenceStyle t
  ShortStyle :: Idea t      => SentenceStyle t -- TODO: Short plural?

-- | Used in 'Ch' constructor to determine the capitalization of a term.
-- CapF is for capitalizing the first word from the 'UID' of the given term.
-- CapW is for capitalizing all words from the 'UID' of the given term.
-- Mirrors 'CapFirst' and 'CapWords' from 'CapitalizationRule'.
data TermCapitalization = CapF | CapW | NoCap

-- | Holds any extra information needed for a 'Reference', be it an equation, pages, a note, or nothing.
data RefInfo = None
             | Equation [Int]
             | Page [Int]
             | RefNote String

-- | Used for holding the short form of a name (as a 'Sentence' with a wrapper).
newtype ShortName = ShortNm Sentence

-- | A 'ShortName' is the text to be displayed for a link.
--
--   Used for referencing within a document that can include symbols and whatnot if required.
--   Visible in the typeset documents (pdf).
class HasShortName  s where
  shortname :: s -> ShortName

-- | A 'TermRef' is a Term Reference (via a UID) as well as information on how to
-- display it.
data TermRef t = TermRef
  { sentStyle :: SentenceStyle t
  , termCap   :: TermCapitalization
  , uidref    :: UIDRef t
  }

-- | A 'SymbolRef' is a reference (to a chunk), given by reference, which is
-- always used for its underlying Symbol.
data SymbolRef t where
  SyRef :: (Idea t, HasSpace t, HasSymbol t Stage) => UIDRef t -> SymbolRef t

fromSyRef :: SymbolRef t -> UIDRef t
fromSyRef (SyRef a) = a

-- | A referable chunk (RefCh), has a display name
-- ('Sentence'), and additional reference display information
-- ('RefInfo').
data RefCh t where
  RC :: (IsChunk t, HasRefAddress t, HasShortName t) =>
    UIDRef t -> Sentence -> RefInfo -> RefCh t
-- | For writing 'Sentence's via combining smaller elements.
-- 'Sentence's are made up of some known vocabulary of things:
--
--     * units (their visual representation)
--     * words (via 'String's)
--     * special characters
--     * accented letters
--     * references to specific layout objects
infixr 5 :+:
data Sentence where
  -- | Ch holds a term reference that needs to be looked up
  Ch    :: TermRef t -> Sentence
  -- | Like a term reference, but only ever used for the underlying Symbol
  SyCh  :: SymbolRef t -> Sentence
  -- | Converts a unit symbol into a usable Sentence form.
  Sy    :: USymb -> Sentence
  -- | Directly embeds a 'NP'
  NP    :: NP -> Sentence
  -- | Constructor for 'String's, used often for descriptions in Chunks.
  S     :: String -> Sentence
  -- | Converts the graphical representation of a symbol into a usable Sentence form.
  P     :: Symbol -> Sentence       -- should not be used in examples?
  -- | Lifts a model expression drectly into a Sentence.
  E     :: ModelExpr -> Sentence
  -- | Takes a typed reference to a referable chunk, a display name
  -- ('Sentence'), and any additional reference display information
  -- ('RefInfo'). Resolves the reference later (similar to 'SyCh').
  Ref   :: RefCh t -> Sentence
  -- | Adds quotation marks around a Sentence.
  Quote :: Sentence -> Sentence
  -- | Used for a % symbol.
  Percent :: Sentence
  -- | Direct concatenation of two Sentences (no implicit spaces!).
  (:+:) :: Sentence -> Sentence -> Sentence
  -- | Empty Sentence.
  EmptyS :: Sentence

instance IsString Sentence where
  fromString [] = EmptyS
  fromString ss = S ss

-- | Pulls the short form (as a 'Sentence') out of a 'ShortName'.
getSentSN :: ShortName -> Sentence
getSentSN (ShortNm s) = s

-- | Smart constructor for making a 'Sentence' into a 'ShortName'.
shortname' :: Sentence -> ShortName
shortname' = ShortNm

-- | Sentences can be concatenated.
instance Semigroup Sentence where
  l <> EmptyS = l
  EmptyS <> r = r
  l <> r = l :+: r

-- | Sentences can be empty or directly concatenated.
instance Monoid Sentence where
  mempty = EmptyS

eS :: ModelExpr -> Sentence
eS = E

eS' :: Express t => t -> Sentence
eS' = E . express

-- | Gets a symbol and places it in a 'Sentence'.
ch :: (Idea t, HasSpace t, HasSymbol t Stage) => t -> Sentence
ch s = SyCh $ SyRef $ hide s

-- | Smart constructors for turning a 'UIDRef' into a 'Sentence'.
sentencePlural, sentenceTerm, sentenceTermCapW :: NamedIdea t => UIDRef t -> Sentence
-- | Gets plural term of 'UIDRef'.
sentencePlural   = Ch . TermRef PluralTerm NoCap
-- | Gets singular form of 'UIDRef'.
sentenceTerm     = Ch . TermRef TermStyle NoCap
sentenceTermCapW = Ch . TermRef TermStyle CapW

-- | Gets short form of 'UIDRef'.
sentenceShort, sentenceShortCapW :: Idea t => UIDRef t -> Sentence
sentenceShort  = Ch . TermRef ShortStyle NoCap
sentenceShortCapW  = Ch . TermRef ShortStyle CapW

-- | Helper for wrapping 'Sentence's in parentheses.
sParen :: Sentence -> Sentence
sParen x = S "(" :+: x :+: S ")"

-- | Helper for concatenating two 'Sentence's with a space-surrounded dash between them.
sDash :: Sentence -> Sentence -> Sentence
sDash a b = a +:+ S "-" +:+ b

-- | Helper for concatenating two 'Sentence's with a space between them.
(+:+) :: Sentence -> Sentence -> Sentence
EmptyS +:+ b = b
a +:+ EmptyS = a
a +:+ b = a :+: S " " :+: b

-- | Helper for concatenating two 'Sentence's with a comma and space between them.
sC :: Sentence -> Sentence -> Sentence
a `sC` b = a :+: S "," +:+ b

-- | Helper which concatenates two 'Sentence's using '+:+' and appends a period.
(+:+.) :: Sentence -> Sentence -> Sentence
a +:+. b = a +:+ b :+: S "."

-- | Helper which appends a period to the end of a 'Sentence' (used often as a post-fix operator).
(!.) :: Sentence -> Sentence
(!.) a = a :+: S "."

-- | Helper which concatenates two sentences using '+:+' and appends a colon.
(+:) :: Sentence -> Sentence -> Sentence
a +: b = a +:+ b :+: S ":"

-- | Capitalizes a Sentence.
capSent :: Sentence -> Sentence
capSent (S (s:ss)) = S (toUpper s : ss)
--capSent (phrase x) = atStart x
--capSent (plural x) = atStart' x
capSent (a :+: b)  = capSent a :+: b
capSent x          = x

-- | Helpers for extracting references -----------------------------------------

-- | Generic traverse of all positions that could lead to /symbolic/ 'UID's from 'Sentence's.
getUIDs :: Sentence -> [UID]
getUIDs (Ch _) = []
getUIDs (SyCh (SyRef a))    = [raw a]
getUIDs Sy {}               = []
getUIDs NP {}               = []
getUIDs S {}                = []
getUIDs P {}                = []
getUIDs Ref {}              = []
getUIDs Percent             = []
getUIDs ((:+:) a b)         = getUIDs a <> getUIDs b
getUIDs (Quote a)           = getUIDs a
getUIDs (E a)               = meDep a
getUIDs EmptyS              = []

-----------------------------------------------------------------------------
-- And now implement the exported traversals all in terms of the above
-- | This is to collect /symbolic/ 'UID's that are printed out as a 'Symbol'.
sdep :: Sentence -> Set.Set UID
sdep = Set.fromList . getUIDs
{-# INLINE sdep #-}

-- | Generic traverse of all positions that could lead to /abbreviated/
-- 'IdeaUIDRef's from 'Sentence's, without descending into expressions.
ideaDeps :: Sentence -> Set.Set IdeaUIDRef
ideaDeps (Quote a)           = ideaDeps a
ideaDeps ((:+:) a b)         = ideaDeps a `Set.union` ideaDeps b
ideaDeps (Ch (TermRef ShortStyle _ a)) = Set.singleton (IdeaUIDRef a)
ideaDeps (Ch (TermRef TermStyle _ _))  = mempty
ideaDeps (Ch (TermRef PluralTerm _ _)) = mempty
ideaDeps SyCh {}             = mempty
ideaDeps Sy {}               = mempty
ideaDeps NP {}               = mempty
ideaDeps S {}                = mempty
ideaDeps Percent             = mempty
ideaDeps P {}                = mempty
ideaDeps Ref {}              = mempty
ideaDeps E {}                = mempty
ideaDeps EmptyS              = mempty
{-# INLINE ideaDeps #-}

-- | Generic traverse of all positions that could lead to /reference/ 'UID's from 'Sentence's.
lnames :: Sentence -> Set.Set UID
lnames Ch {}       = Set.empty
lnames SyCh {}     = Set.empty
lnames Sy {}       = Set.empty
lnames NP {}       = Set.empty
lnames S {}        = Set.empty
lnames Percent     = Set.empty
lnames P {}        = Set.empty
lnames (Ref (RC a _ _)) = Set.singleton (raw a)
lnames ((:+:) a b) = lnames a `Set.union` lnames b
lnames Quote {}    = Set.empty
lnames E {}        = Set.empty
lnames EmptyS      = Set.empty
{-# INLINE lnames #-}

instance HasChunkRefs Sentence where
  chunkRefs (Ch tr)      = Set.singleton (raw $ uidref tr)
  chunkRefs (SyCh u)     = Set.singleton (raw $ fromSyRef u)
  chunkRefs (Sy _)       = mempty
  chunkRefs NP {}        = mempty
  chunkRefs S {}         = mempty
  chunkRefs (P _)        = mempty
  chunkRefs (E e)        = chunkRefs e
  chunkRefs (Ref (RC u dn _)) = Set.insert (raw u) (chunkRefs dn)
  chunkRefs (Quote s)    = chunkRefs s
  chunkRefs Percent      = mempty
  chunkRefs (a :+: b)    = chunkRefs a `Set.union` chunkRefs b
  chunkRefs EmptyS       = mempty
  {-# INLINABLE chunkRefs #-}

instance HasChunkRefs ShortName where
  chunkRefs = chunkRefs . getSentSN
  {-# INLINABLE chunkRefs #-}
