-- | Contains Sentences and helpers functions.
module Language.Drasil.Sentence (
  -- * Types
  -- ** Sentence
  Sentence, SentenceF(..),
  -- ** Context Types
  SentenceStyle(..), RefInfo(..), TermCapitalization(..),
  TermRef(..), RefCh(..), SymbolRef(..),
  -- ** Short Names
  ShortName, HasShortName(..), shortname', shortname'', getSentSN,
  -- * Functions and constructors
  (+:+), (+:+.), (+:), (!.), capSent, ch, eS, eS', sC, sDash, sParen,
  sentencePlural, sentenceShort,
  sentenceTerm, sentenceTermCapW, sentenceShortCapW,
  sdep, ideaDeps, lnames,
  quote, symbolS,
  -- * Extractors
  modelExprs
) where

import Data.Char (toUpper)
import Data.Kind (Type)
import qualified Data.Set as Set
import Data.String (IsString (..))

import Drasil.Database (HasChunkRefs(..), UID, IsChunk, IsChunk, UIDRef,
  hide, raw)
import Data.Trifunctor (Trifunctor(trimap)) -- from `drasil-utils`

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
data TermRef where
  TermRef :: SentenceStyle t -> TermCapitalization -> UIDRef t -> TermRef

-- | A 'SymbolRef' is a reference (to a chunk), given by reference, which is
-- always used for its underlying Symbol.
data SymbolRef where
  SyRef :: (Idea t, HasSpace t, HasSymbol t Stage) => UIDRef t -> SymbolRef

-- | A referable chunk (RefCh), has a display name
-- ('Sentence'), and additional reference display information
-- ('RefInfo').
data RefCh where
  RC :: (IsChunk t, HasRefAddress t, HasShortName t) =>
    UIDRef t -> Sentence -> RefInfo -> RefCh

-- | For writing 'Sentence's via combining smaller elements.
-- 'Sentence's are made up of some known vocabulary of things:
--
--     * units (their visual representation)
--     * words (via 'String's)
--     * special characters
--     * accented letters
--     * references to specific layout objects
infixr 5 :+:
data SentenceF (a :: Type) (b :: Type) (c :: Type) :: Type where
  -- | Ch holds a term reference that needs to be looked up
  Ch    :: a -> SentenceF a b c
  -- | Like a term reference, but only ever used for the underlying Symbol
  SyCh  :: b -> SentenceF a b c
  -- | Converts a unit symbol into a usable Sentence form.
  Sy    :: USymb -> SentenceF a b c
  -- | Directly embeds a 'NP'
  NP    :: NP -> SentenceF a b c
  -- | Constructor for 'String's, used often for descriptions in Chunks.
  S     :: String -> SentenceF a b c
  -- | Converts the graphical representation of a symbol into a usable Sentence form.
  P     :: Symbol -> SentenceF a b c       -- should not be used in examples?
  -- | Lifts a model expression drectly into a Sentence.
  E     :: ModelExpr -> SentenceF a b c
  -- | Takes a typed reference to a referable chunk, a display name
  -- ('Sentence'), and any additional reference display information
  -- ('RefInfo'). Resolves the reference later (similar to 'SyCh').
  Ref   :: c -> SentenceF a b c
  -- | Adds quotation marks around a Sentence.
  Quote :: SentenceF a b c -> SentenceF a b c
  -- | Used for a % symbol.
  Percent :: SentenceF a b c
  -- | Direct concatenation of two Sentences (no implicit spaces!).
  (:+:) :: SentenceF a b c -> SentenceF a b c -> SentenceF a b c
  -- | Empty Sentence.
  EmptyS :: SentenceF a b c

type Sentence = SentenceF TermRef SymbolRef RefCh

instance IsString Sentence where
  fromString [] = EmptyS
  fromString ss = S ss

-- | Pulls the short form (as a 'Sentence') out of a 'ShortName'.
getSentSN :: ShortName -> Sentence
getSentSN (ShortNm s) = s

-- | Smart constructor for making a 'Sentence' into a 'ShortName'.
shortname' :: Sentence -> ShortName
shortname' = ShortNm

-- | Allow people to make a 'ShortName' from a 'String' directly
shortname'' :: String -> ShortName
shortname'' = ShortNm . S

-- | Sentences can be concatenated.
instance Semigroup (SentenceF a b c) where
  l <> EmptyS = l
  EmptyS <> r = r
  l <> r = l :+: r

-- | Sentences can be empty or directly concatenated.
instance Monoid (SentenceF a b c) where
  mempty = EmptyS

-- Various constructors

quote :: SentenceF a b c -> SentenceF a b c
quote = Quote

symbolS :: Symbol -> SentenceF a b c
symbolS = P

eS :: ModelExpr -> SentenceF a b c
eS = E

eS' :: Express t => t -> SentenceF a b c
eS' = E . express

-- | Gets a symbol and places it in a 'Sentence'.
ch :: (Idea t, HasSpace t, HasSymbol t Stage) => t -> SentenceF a SymbolRef c
ch s = SyCh $ SyRef $ hide s

-- | Smart constructors for turning a 'UIDRef' into a 'Sentence'.
sentencePlural, sentenceTerm, sentenceTermCapW :: NamedIdea t => UIDRef t -> SentenceF TermRef b c
-- | Gets plural term of 'UIDRef'.
sentencePlural   = Ch . TermRef PluralTerm NoCap
-- | Gets singular form of 'UIDRef'.
sentenceTerm     = Ch . TermRef TermStyle NoCap
sentenceTermCapW = Ch . TermRef TermStyle CapW

-- | Gets short form of 'UIDRef'.
sentenceShort, sentenceShortCapW :: Idea t => UIDRef t -> SentenceF TermRef b c
sentenceShort  = Ch . TermRef ShortStyle NoCap
sentenceShortCapW  = Ch . TermRef ShortStyle CapW

-- | Helper for wrapping 'Sentence's in parentheses.
sParen :: SentenceF a b c -> SentenceF a b c
sParen x = S "(" :+: x :+: S ")"

-- | Helper for concatenating two 'Sentence's with a space-surrounded dash between them.
sDash :: SentenceF a b c -> SentenceF a b c -> SentenceF a b c
sDash a b = a +:+ S "-" +:+ b

-- | Helper for concatenating two 'Sentence's with a space between them.
(+:+) :: SentenceF a b c -> SentenceF a b c -> SentenceF a b c
EmptyS +:+ b = b
a +:+ EmptyS = a
a +:+ b = a :+: S " " :+: b

-- | Helper for concatenating two 'Sentence's with a comma and space between them.
sC :: SentenceF a b c -> SentenceF a b c -> SentenceF a b c
a `sC` b = a :+: S "," +:+ b

-- | Helper which concatenates two 'Sentence's using '+:+' and appends a period.
(+:+.) :: SentenceF a b c -> SentenceF a b c -> SentenceF a b c
a +:+. b = a +:+ b :+: S "."

-- | Helper which appends a period to the end of a 'Sentence' (used often as a post-fix operator).
(!.) :: SentenceF a b c -> SentenceF a b c
(!.) a = a :+: S "."

-- | Helper which concatenates two sentences using '+:+' and appends a colon.
(+:) :: SentenceF a b c -> SentenceF a b c -> SentenceF a b c
a +: b = a +:+ b :+: S ":"

-- | Capitalizes a Sentence.
capSent :: SentenceF a b c -> SentenceF a b c
capSent (S (s:ss)) = S (toUpper s : ss)
--capSent (phrase x) = atStart x
--capSent (plural x) = atStart' x
capSent (a :+: b)  = capSent a :+: b
capSent x          = x

-- | Helpers for extracting references -----------------------------------------

-- | Generic traverse of all positions that could lead to /symbolic/ 'UID's from 'Sentence's.
getUIDs :: SentenceF a SymbolRef c -> [UID]
getUIDs (Ch _)           = []
getUIDs (SyCh (SyRef a)) = [raw a]
getUIDs Sy {}            = []
getUIDs NP {}            = []
getUIDs S {}             = []
getUIDs P {}             = []
getUIDs Ref {}           = []
getUIDs Percent          = []
getUIDs ((:+:) a b)      = getUIDs a <> getUIDs b
getUIDs (Quote a)        = getUIDs a
getUIDs (E a)            = meDep a
getUIDs EmptyS           = []

-----------------------------------------------------------------------------
-- And now implement the exported traversals all in terms of the above
-- | This is to collect /symbolic/ 'UID's that are printed out as a 'Symbol'.
sdep :: SentenceF a SymbolRef c -> Set.Set UID
sdep = Set.fromList . getUIDs
{-# INLINE sdep #-}

-- | Generic traverse of all positions that could lead to /abbreviated/
-- 'IdeaUIDRef's from 'Sentence's, without descending into expressions.
ideaDeps :: SentenceF TermRef b c -> Set.Set IdeaUIDRef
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
lnames :: SentenceF a b RefCh -> Set.Set UID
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

-----------------------------------------------------------------------------
-- * More extractors

-- | Extracts all 'ModelExpr's mentioned in a 'Sentence'.
-- TODO: move to Language.Drasil.Sentence
modelExprs :: Sentence -> [ModelExpr]
modelExprs ((:+:) s1 s2) = modelExprs s1 <> modelExprs s2
modelExprs (E e) = [e]
modelExprs Ch{} = []
modelExprs SyCh{} = []
modelExprs Sy{} = []
modelExprs NP{} = []
modelExprs S{} = []
modelExprs P{} = []
modelExprs (Ref (RC _ s _)) = modelExprs s
modelExprs (Quote s) = modelExprs s
modelExprs Percent = []
modelExprs EmptyS = []

instance HasChunkRefs (SentenceF TermRef SymbolRef RefCh) where
  chunkRefs (Ch (TermRef _ _ u)) = Set.singleton (raw u)
  chunkRefs (SyCh (SyRef u))     = Set.singleton (raw u)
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

-----------------------------------------------------------------------------
-- * Generic traversing routines
instance Trifunctor SentenceF where
  trimap f _ _ (Ch a)           = Ch $ f a
  trimap _ g _ (SyCh b)         = SyCh $ g b
  trimap _ _ _ (Sy a)           = Sy a
  trimap _ _ _ (NP a)           = NP a
  trimap _ _ _ (S a)            = S a
  trimap _ _ _ (P a)            = P a
  trimap _ _ h (Ref c)          = Ref $ h c
  trimap _ _ _ Percent          = Percent
  trimap f g h ((:+:) a b)      = trimap f g h a :+: trimap f g h b
  trimap f g h (Quote a)        = Quote (trimap f g h a)
  trimap _ _ _ (E a)            = E a
  trimap _ _ _ EmptyS           = EmptyS
