-- SPDX-License-Identifier: Apache-2.0
-- | Native oracle launcher for the bound-task FFI proof corpus.
--
-- STATUS: acceptance prep; capture QUEUED (see
-- notes/evidence/boundtask/0028-boundproof-matrix.md), NOT run.
-- Capture profile: threaded RTS, @-threaded@, exactly the pinned GHC
-- 9.14 oracle binary; link @btproof_probe.c@ into the binary (no
-- runtime compilation, no @-L@ path probing).
--
-- Output contract: one @btproof.<leg>.<field>=<value>@ line per
-- observation, legs in fixed order, stdout flushed after each leg so a
-- hung leg is attributable to its section. The only hard failures are
-- the ABI gate below and the legs' own protocol-integrity trips.
module Main (main) where

import BtProofEntry
  ( LegResult, btproofAbi, legCap0, legCommonWorker, legErrno
  , legForkProgress, legLeases, legMaskMatrix, legRepeatFlush
  , legReturnBeforeBind, legRoundtrip, legTlsIsolation
  )
import Control.Monad (unless)
import System.IO (BufferMode (LineBuffering), hFlush, hSetBuffering, stdout)

legs :: [(String, IO LegResult)]
legs =
  [ ("roundtrip", legRoundtrip)
  , ("forkProgress", legForkProgress)
  , ("errno", legErrno)
  , ("maskMatrix", legMaskMatrix)
  , ("leases", legLeases)
  , ("repeatFlush", legRepeatFlush)
  , ("commonWorker", legCommonWorker)
  , ("tlsIsolation", legTlsIsolation)
  , ("returnBeforeBind", legReturnBeforeBind)
  , ("cap0", legCap0)
  ]

runLeg :: (String, IO LegResult) -> IO ()
runLeg (name, leg) = do
  rows <- leg
  mapM_ (\(field, value) -> putStrLn ("btproof." ++ name ++ "." ++ field ++ "=" ++ value)) rows
  hFlush stdout

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  abi <- btproofAbi
  unless (abi == 1) (ioError (userError ("btproof ABI mismatch: " ++ show abi)))
  putStrLn "btproof.abi=1"
  hFlush stdout
  mapM_ runLeg legs
