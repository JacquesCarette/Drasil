-- | Defines the two kinds of notation for how "floating point" numbers can be displayed
module Language.Drasil.Nugget.Notation (Notation(Scientific, Engineering)) where

-- | Notation can be scientific or for engineering.
data Notation = Scientific
              | Engineering

