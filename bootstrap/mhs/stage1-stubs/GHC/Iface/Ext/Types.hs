-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows compiler/GHC/Iface/Ext/Types.hs.
-- Only what GHC.Driver.Main needs; HIE files are not written in Stage 1.
-- GHC.Iface.Ext.Fields is untouched (used by ModIface, Iface.Load, Iface.Make).
module GHC.Iface.Ext.Types
  ( HieFile(..)
  , HieASTs(..)
  , getAsts
  ) where

import GHC.Prelude
import GHC.Unit.Types (Module)
import GHC.Utils.Outputable

newtype HieASTs a = HieASTs ()

data HieFile = HieFile
  { hie_module :: Module
  , hie_asts   :: HieASTs ()
  }

instance Outputable (HieASTs a) where
  ppr _ = text "<HIE disabled in mhs stage1>"

getAsts :: HieASTs a -> ()
getAsts (HieASTs u) = u
