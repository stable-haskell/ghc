-- SPDX-License-Identifier: Apache-2.0
-- Frontend plugin that does NOT drive the pipeline.
--
-- 2026-09-06 tenth AC10 review, finding 1. This fixture was used to argue that
-- AC8's frontend kind was UNRESOLVED-BY-CONSTRUCTION, on the reasoning that a
-- FrontendPlugin replaces the pipeline so no exported STG exists. That was
-- FALSE, and circular: this plugin never calls GHC.load, so the absence of STG
-- was chosen by the fixture rather than being a property of frontend plugins.
-- The arm built on it could not fail -- it asserted the absence of output its
-- own fixture declined to generate.
--
-- Ac8FrontendRw.hs is the real demonstration: it installs a static Core pass
-- AND drives the pipeline, and its rewrite appears in the adapter dump.
-- This file is kept only as the negative half of that pair.
module Ac8Frontend (frontendPlugin) where

import GHC.Plugins
import System.IO (hFlush, hPutStrLn, stderr)

frontendPlugin :: FrontendPlugin
frontendPlugin =
  defaultFrontendPlugin
    { frontend = \opts srcs ->
        liftIO $ do
          let msg =
                unlines
                  [ "AC8-FRONTEND-RAN"
                  , "opts=" ++ show opts
                  , "srcs=" ++ show (map fst srcs)
                  ]
          writeFile "AC8-FRONTEND-RAN.txt" msg
          hPutStrLn stderr msg
          hFlush stderr
    }
