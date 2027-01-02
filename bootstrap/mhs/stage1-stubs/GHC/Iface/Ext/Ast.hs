-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows compiler/GHC/Iface/Ext/Ast.hs.
module GHC.Iface.Ext.Ast ( mkHieFile ) where

import GHC.Prelude
import GHC.Iface.Ext.Types (HieFile)
import GHC.Utils.Panic (panic)

-- | Called from GHC.Driver.Main only under @-fwrite-ide-info@.
mkHieFile :: Monad m => modSummary -> tcGblEnv -> renamedSource -> m HieFile
mkHieFile _ _ _ = panic "-fwrite-ide-info is not supported by the mhs Stage 1 compiler"
