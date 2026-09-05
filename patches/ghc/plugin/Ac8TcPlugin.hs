-- SPDX-License-Identifier: Apache-2.0
-- Typechecker plugin: rewrite Ac8Fam to the Nat literal 434343.
module Ac8TcPlugin (plugin) where

import GHC.Core.Coercion (mkUnivCo)
import GHC.Core.Reduction (Reduction(..))
import GHC.Core.TyCo.Rep (UnivCoProvenance(..))
import GHC.Core.TyCon (TyCon)
import GHC.Core.Type (mkNumLitTy, mkTyConApp)
import GHC.Plugins hiding (TcPlugin)
import GHC.Tc.Plugin
  ( TcPluginM
  , findImportedModule
  , lookupOrig
  , tcLookupTyCon
  , tcPluginIO
  )
import GHC.Tc.Types
  ( TcPlugin(..)
  , TcPluginSolveResult(TcPluginOk)
  , TcPluginRewriteResult(..)
  , TcPluginRewriter
  )
import GHC.Types.PkgQual (PkgQual(NoPkgQual))
import GHC.Types.Unique.FM (listToUFM)
import GHC.Unit.Finder (FindResult(..))

plugin :: Plugin
plugin =
  defaultPlugin
    { pluginRecompile = purePlugin
    , tcPlugin = \_ -> Just ac8Tc
    }

ac8Tc :: TcPlugin
ac8Tc =
  TcPlugin
    { tcPluginInit = do
        tcPluginIO (putStrLn "AC8-TC-PLUGIN-INIT")
        lookupFam
    , tcPluginSolve = \_ _ _ _ -> pure $ TcPluginOk [] []
    , tcPluginRewrite = \fam -> listToUFM [(fam, rewrite fam)]
    , tcPluginStop = \_ -> pure ()
    }

lookupFam :: TcPluginM TyCon
lookupFam = do
  found <- findImportedModule (mkModuleName "Ac8TcDefs") NoPkgQual
  md <- case found of
    Found _ m -> pure m
    _ -> error "Ac8TcPlugin: Ac8TcDefs not found"
  nm <- lookupOrig md (mkTcOcc "Ac8Fam")
  tcLookupTyCon nm

rewrite :: TyCon -> TcPluginRewriter
rewrite fam _env _givens _args = do
  tcPluginIO (putStrLn "AC8-TC-PLUGIN-REWRITE")
  let orig = mkTyConApp fam []
      res = mkNumLitTy 434343
      co = mkUnivCo (PluginProv "Ac8TcPlugin") [] Nominal orig res
  pure $ TcPluginRewriteTo (Reduction co res) []
