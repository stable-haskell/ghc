-- SPDX-License-Identifier: Apache-2.0
-- Frontend plugin. Replaces the usual compilation pipeline (--frontend).
-- It does not call GHC.load / oneShot, so Core/STG/the adapter dump
-- never run.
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
