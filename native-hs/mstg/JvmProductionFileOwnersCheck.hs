-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import Control.Monad (forM_, unless, when)
import JvmEmitVerify (loaderAllowsGuestRef, loaderAllowsRef)

-- Both compiler gates must agree with the production Loader on the
-- LinuxOFD entry point, the parked open path and their private helpers.
main :: IO ()
main = forM_ [loaderAllowsGuestRef owner, loaderAllowsRef owner []] $ \allowed -> do
  forM_ ["OfdWaitOps", "OpenRequestOps", "FdWaitOps"] $ \name ->
    unless (allowed ("ghcjvm/rts/" ++ name)) (fail ("refused " ++ name))
  forM_ ["OfdWaitOps$Request", "OpenRequestOps$Request", "OfdWaitOpsExtra", "RootSnapshot"] $ \name ->
    when (allowed ("ghcjvm/rts/" ++ name)) (fail ("permitted " ++ name))
  where
    owner = "hs/GHC/Internal/IO/Handle/Lock/LinuxOFD"
