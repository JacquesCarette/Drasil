{-# Language TemplateHaskell #-}
-- | For defining units built from a concept.
module Language.Drasil.Chunk.UnitDefn (
  -- * Classes
  MayHaveUnit(getUnit),
  IsUnit(getUnits),
  -- * Chunk Type
  UnitDefn(..),
  -- * Constructors
  baseUnit, derivedUnit, derivedUnitScale, derivedUnitShift,
  compoundUnit, compoundUnitScale, compoundUnitShift,
  -- * Unit Combinators ('UnitEquation's)
  (^:), (/:), (*:), (*$), (/$), (^$),
  -- * Helpers
  fromUDefn, compUnitDefn, unitSymbol
) where

import Control.Lens ((^.), makeLenses, view)
import Control.Arrow (second)
import qualified Data.Set as Set

import Drasil.Database (HasChunkRefs(..), UID, HasUID(..), mkUid, nsUid)

import Language.Drasil.Chunk.NamedIdea (NamedIdea(term), Idea(getA))
import Language.Drasil.Sentence (Sentence(..))
import Language.Drasil.Classes (Definition(defn), HasUnitSymbol(usymb),
  IsUnit(udefn, getUnits))
import Language.Drasil.NaturalLanguage.English.NounPhrase (NP)
import Language.Drasil.Nugget.Symbol (Symbol)
import Language.Drasil.UnitLang (USymb(US), UDefn(UScale, USynonym, UShift),
  compUSymb, fromUDefn, getUSymb, getDefn, UnitSymbol(BaseSI, DerivedSI, Defined))

-- | For defining units.
-- It has a 'UID', a term ('NP') and a definition ('Sentence') that say what
-- kind of unit it is, a unit symbol (the only short form a unit has), and a
-- list of 'UID' of the units that make up the definition.
--
-- Ex. Meter is a unit of length defined by the symbol (m).
data UnitDefn = UD { _uUid  :: UID
                   , _uName :: NP
                   , _uDefn :: Sentence
                   , _cas   :: UnitSymbol
                   , _cu    :: [UID] }
makeLenses ''UnitDefn

-- | The chunks referenced by a 'UnitDefn': those in its definition, and the
-- units that make it up.
instance HasChunkRefs UnitDefn where
  chunkRefs (UD _ _ dsc _ contribs) = chunkRefs dsc <> Set.fromList contribs
  {-# INLINABLE chunkRefs #-}

-- | Finds the 'UID' of the 'UnitDefn'.
instance HasUID        UnitDefn where uid = uUid
-- | Finds the term ('NP') of the 'UnitDefn'.
instance NamedIdea     UnitDefn where term   = uName
-- | A unit has no abbreviation: its unit symbol is its only short form.
instance Idea          UnitDefn where getA _ = Nothing
-- | Finds the definition of the 'UnitDefn'.
instance Definition    UnitDefn where defn = uDefn
-- | Equal if 'Symbol's are equal.
instance Eq            UnitDefn where a == b = usymb a == usymb b
-- | Finds the unit symbol of the 'UnitDefn'.
instance HasUnitSymbol UnitDefn where usymb = getUSymb . view cas
-- | Gets the UnitDefn and contributing units.
instance IsUnit        UnitDefn where
  udefn = getDefn . view cas  -- Finds unit definition of UnitDefn.
  getUnits = view cu  -- Finds list of contributing units through UIDs from a UnitDefn.

-- | Types may contain a unit ('UnitDefn').
class MayHaveUnit u where
   getUnit :: u -> Maybe UnitDefn

-- | Takes a contributing unit (['UID']) and a symbol ('USymb').
data UnitEquation = UE {_contributingUnit :: [UID]
                       , _us :: USymb}
makeLenses ''UnitEquation
instance HasUnitSymbol UnitEquation where usymb u = u ^. us
-- ^ Finds the unit symbol ('USymb') for a 'UnitEquation'.

-- | Extract the 'UnitSymbol' of a 'UnitDefn'.
unitSymbol :: UnitDefn -> UnitSymbol
unitSymbol = (^. cas)

-- | Create a base unit (one not defined in terms of any other unit, e.g. m, kg)
-- from a 'UID' string, term, definition, and its symbol.
baseUnit :: String -> NP -> String -> Symbol -> UnitDefn
baseUnit idStr trm dsc sym =
  UD (unitUid idStr) trm (S dsc) (BaseSI $ US [(sym, 1)]) []

-- | Create a derived unit (a combination of other units that has its own
-- special symbol, e.g. N) from a 'UID' string, term, definition, its symbol,
-- and the unit equation it is defined by.
derivedUnit :: String -> NP -> String -> Symbol -> UnitEquation -> UnitDefn
derivedUnit idStr trm dsc sym ueq =
  UD (unitUid idStr) trm (S dsc)
     (DerivedSI (US [(sym,1)]) (usymb ueq) (USynonym $ usymb ueq))
     (ueq ^. contributingUnit)

-- | Create a derived unit that is a scaled version of another unit
-- from a 'UID' string, term, definition, its symbol, the scaling factor,
-- and the unit being scaled.
derivedUnitScale :: String -> NP -> String -> Symbol -> Double -> UnitDefn -> UnitDefn
derivedUnitScale idStr trm dsc sym factor base =
  UD (unitUid idStr) trm (S dsc)
     (DerivedSI (US [(sym, 1)]) (usymb base) (UScale factor (usymb base)))
     [base ^. uid]

-- | Create a derived unit that is a shifted version of another unit
-- (e.g. centigrade = kelvin - 273.15) from a 'UID' string, term, definition,
-- its symbol, the shift factor, and the unit being shifted.
derivedUnitShift :: String -> NP -> String -> Symbol -> Double -> UnitDefn -> UnitDefn
derivedUnitShift idStr trm dsc sym factor base =
  UD (unitUid idStr) trm (S dsc)
     (DerivedSI (US [(sym, 1)]) (usymb base) (UShift factor (usymb base)))
     [base ^. uid]

-- | Create a compound unit (a combination of other units without its own
-- special symbol, e.g. m/s) from a 'UID' string, term, definition, and the
-- unit equation it is defined by.
compoundUnit :: String -> NP -> String -> UnitEquation -> UnitDefn
compoundUnit idStr trm dsc ueq =
  UD (unitUid idStr) trm (S dsc)
     (Defined (usymb ueq) (USynonym $ usymb ueq))
     (ueq ^. contributingUnit)

-- | Create a defined unit that is a scaled version of another unit
-- (e.g. millimetre = 0.001 × metre) from a 'UID' string, term, definition,
-- its symbol, the scaling factor, and the unit being scaled.
compoundUnitScale :: String -> NP -> String -> Symbol -> Double -> UnitDefn -> UnitDefn
compoundUnitScale idStr trm dsc sym factor base =
  UD (unitUid idStr) trm (S dsc)
     (Defined (US [(sym, 1)]) (UScale factor (usymb base)))
     [base ^. uid]

-- | Create a defined unit that is a shifted version of another unit
-- from a 'UID' string, term, definition, its symbol, the shift factor,
-- and the unit being shifted.
compoundUnitShift :: String -> NP -> String -> Symbol -> Double -> UnitDefn -> UnitDefn
compoundUnitShift idStr trm dsc sym factor base =
  UD (unitUid idStr) trm (S dsc)
     (Defined (US [(sym, 1)]) (UShift factor (usymb base)))
     [base ^. uid]

-- | Build the 'UID' of a unit from its name, in the "unit" namespace.
unitUid :: String -> UID
unitUid = nsUid "unit" . mkUid

---------------------------------------------------------
--- These conveniences go here, because we need the class
-- | Combinator for raising a unit to a power.
(^:) :: UnitDefn -> Integer -> UnitEquation
u ^: i = UE [u ^. uid] (upow (usymb u))
  where
    upow (US l) = US $ second (* i) <$> l

-- | Combinator for dividing one unit by another.
(/:) :: UnitDefn -> UnitDefn -> UnitEquation
u1 /: u2 = let US l1 = usymb u1
               US l2 = usymb u2 in
  UE [u1 ^. uid, u2 ^. uid] (US $ l1 <> fmap (second negate) l2)

-- | Combinator for multiplying two units together.
(*:) :: UnitDefn -> UnitDefn -> UnitEquation
u1 *: u2 = let US l1 = usymb u1
               US l2 = usymb u2 in
  UE [u1 ^. uid, u2 ^. uid] (US $ l1 <> l2)

-- | Combinator for multiplying a unit and a symbol.
(*$) :: UnitDefn -> UnitEquation -> UnitEquation
u1 *$ u2 = let US l1 = usymb u1
               US l2 = usymb u2 in
  UE (u1 ^. uid : u2 ^. contributingUnit) (US $ l1 <> l2)

-- | Combinator for dividing a unit and a symbol.
(/$) :: UnitDefn -> UnitEquation -> UnitEquation
u1 /$ u2 = let US l1 = usymb u1
               US l2 = usymb u2 in
  UE (u1 ^. uid : u2 ^. contributingUnit) (US $ l1 <> fmap (second negate) l2)

-- | Combinator for mulitiplying two unit equations.
(^$) :: UnitEquation -> UnitEquation -> UnitEquation
u1 ^$ u2 = let US l1 = usymb u1
               US l2 = usymb u2 in
  UE (u1 ^. contributingUnit <> u2 ^. contributingUnit) (US $ l1 <> l2)

-- | We don't want an Ord on units, but this still allows us to compare them.
compUnitDefn :: UnitDefn -> UnitDefn -> Ordering
compUnitDefn a b = compUSymb (usymb a) (usymb b)
