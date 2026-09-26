-- SPDX-License-Identifier: Apache-2.0
-- | SF-4 regression: catch with MutVar# free var → 111 (matches CatchFv.entryC).
-- entryM (211) / entryCW (305) covered by the same module's extra JVM entries
-- exercised in CompilerAbiCheck if needed; fingerprint twin is entryC.
module Main (main) where
import Control.Exception
import Data.IORef

main :: IO ()
main = do
  r <- newIORef (11 :: Int)
  c <- catch
    (do _ <- readIORef r; throwIO (userError "x"); pure (0 :: Int))
    (\(_ :: SomeException) -> do v <- readIORef r; pure (v + 100))
  print c
