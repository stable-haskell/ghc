{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Packaged-jar signal fixture: graceful SIGTERM self-shutdown through
-- the packaged launcher (incl its internal re-exec chain).
-- Pinned C shape (RtsAPI.h): void shutdownHaskellAndSignal(int sig,
-- int fastExit), STG_NORETURN. Expected packaged behavior: the owned
-- child dies WIFSIGNALED(SIGTERM) (Python returncode -15), never a
-- 128+sig synthesized status.
--
-- Full native build queues behind the heavy lane (not this task);
-- typecheck only here.
module Main (main) where

import Foreign.C.Types (CInt (..))
import Prelude (IO, Int, fromIntegral)

foreign import ccall safe "shutdownHaskellAndSignal"
  c_shutdownHaskellAndSignal :: CInt -> CInt -> IO ()

sigterm :: Int
sigterm = 15

main :: IO ()
main = c_shutdownHaskellAndSignal (fromIntegral sigterm) 0
