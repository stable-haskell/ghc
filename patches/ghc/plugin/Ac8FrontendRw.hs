-- SPDX-License-Identifier: Apache-2.0
-- Frontend plugin that installs a Core pass and drives the pipeline.
module Ac8FrontendRw (frontendPlugin) where

import GHC
import GHC.Plugins
import GHC.Driver.Env (hsc_plugins)
import GHC.Driver.Monad (modifySession)
import GHC.Driver.Plugins
import Control.Monad (void)

corePlugin :: Plugin
corePlugin = defaultPlugin
  { pluginRecompile = purePlugin
  , installCoreToDos = \_ todos ->
      return (todos ++ [CoreDoPluginPass "ac8-frontend-marker" rw])
  }

rw :: ModGuts -> CoreM ModGuts
rw guts = return guts { mg_binds = map f (mg_binds guts) }
  where
    f (NonRec b _) | occNameString (getOccName b) == "n"
                   = NonRec b (mkUncheckedIntExpr 515151)
    f bind = bind

frontendPlugin :: FrontendPlugin
frontendPlugin = defaultFrontendPlugin
  { frontend = \_opts srcs -> do
      liftIO (putStrLn "AC8-FRONTEND-RW-RAN")
      modifySession $ \hsc ->
        let ps = hsc_plugins hsc
        in hsc { hsc_plugins = ps { staticPlugins =
                   StaticPlugin (PluginWithArgs corePlugin []) False
                   : staticPlugins ps } }
      ts <- mapM (\(s, p) -> guessTarget s Nothing p) srcs
      setTargets ts
      void (load LoadAllTargets)
  }
