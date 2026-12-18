-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows compiler/GHC/Iface/Ext/Debug.hs.
module GHC.Iface.Ext.Debug ( diffFile, validateScopes ) where

import GHC.Prelude
import GHC.Iface.Ext.Types (HieFile)
import GHC.Unit.Types (Module)
import GHC.Utils.Outputable (SDoc)

diffFile :: HieFile -> HieFile -> [SDoc]
diffFile _ _ = []

validateScopes :: Module -> asts -> [SDoc]
validateScopes _ _ = []
