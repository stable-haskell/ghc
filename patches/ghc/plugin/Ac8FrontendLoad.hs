-- SPDX-License-Identifier: Apache-2.0
-- Frontend plugin that DRIVES the normal pipeline via GHC.load.
module Ac8FrontendLoad (frontendPlugin) where

import GHC
import GHC.Plugins
import Control.Monad (void)

frontendPlugin :: FrontendPlugin
frontendPlugin = defaultFrontendPlugin
  { frontend = \_opts srcs -> do
      liftIO (putStrLn "AC8-FRONTEND-LOAD-RAN")
      ts <- mapM (\(s, p) -> guessTarget s Nothing p) srcs
      setTargets ts
      void (load LoadAllTargets)
  }
