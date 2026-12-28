-- | Domains
module Language.Drasil.Nugget.Domains (
  -- * Types
  DomainDesc(..), RTopology(..), DiscreteDomainDesc, ContinuousDomainDesc,
) where

import Data.Traversable          (fmapDefault, foldMapDefault)
import Data.Bifoldable           (Bifoldable(..))
import Data.Bifunctor            (Bifunctor(..))
import Data.Bitraversable        (Bitraversable(..), bimapDefault, bifoldMapDefault)

import Language.Drasil.Nugget.Symbol (Symbol)

-- | Topology of a subset of reals.
data RTopology = Continuous | Discrete

-- | Describes the domain of a 'Symbol' given a topology. Can be bounded or encase all of the domain.
data DomainDesc (tplgy :: RTopology) a b where
  BoundedDD :: Symbol -> RTopology -> a -> b -> DomainDesc 'Discrete a b
  AllDD     :: Symbol -> RTopology -> DomainDesc 'Continuous a b

type DiscreteDomainDesc a b = DomainDesc 'Discrete a b
type ContinuousDomainDesc a b = DomainDesc 'Continuous a b

instance Functor (DomainDesc t a) where
  fmap = fmapDefault

instance Foldable (DomainDesc t a) where
  foldMap = foldMapDefault

instance Traversable (DomainDesc t a) where
  traverse = bitraverse pure

-- | Same idea for a domain description: the two bounds are the two sides.
-- The symbol and topology are kept as they are.
instance Bifunctor (DomainDesc t) where
  bimap = bimapDefault

instance Bifoldable (DomainDesc t) where
  bifoldMap = bifoldMapDefault

instance Bitraversable (DomainDesc t) where
  bitraverse onLo onHi (BoundedDD s top lo hi) =
    BoundedDD s top <$> onLo lo <*> onHi hi
  bitraverse _ _ (AllDD s top) = pure (AllDD s top)
