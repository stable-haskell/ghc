-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows compiler/GHC/HsToCore/Docs.hs.
--
-- Without -haddock / -fwrite-ide-info the renamed declarations are not kept,
-- so the real 'extractDocs' already returns Nothing.
module GHC.HsToCore.Docs (extractDocs) where

import GHC.Prelude
import GHC.Hs.Doc (Docs)
import GHC.Driver.DynFlags (DynFlags)
import GHC.Tc.Types (TcGblEnv)
import Control.Monad.IO.Class (MonadIO)

extractDocs :: MonadIO m => DynFlags -> TcGblEnv -> m (Maybe Docs)
extractDocs _ _ = pure Nothing
