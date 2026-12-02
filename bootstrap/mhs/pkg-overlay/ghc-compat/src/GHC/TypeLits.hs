module GHC.TypeLits
  ( Nat, Symbol, KnownNat(..), KnownSymbol(..)
  , SomeNat(..), SomeSymbol(..), CmpSymbol, AppendSymbol
  ) where

import Data.TypeLits
import Data.Proxy (Proxy)

data SomeNat where
  SomeNat :: KnownNat n => Proxy n -> SomeNat

data SomeSymbol where
  SomeSymbol :: KnownSymbol s => Proxy s -> SomeSymbol

-- These families can occur in polymorphic signatures. MicroHs does not
-- reduce type-level strings, so no reduction equations are defined here.
type family CmpSymbol (a :: Symbol) (b :: Symbol) :: Ordering
type family AppendSymbol (a :: Symbol) (b :: Symbol) :: Symbol
