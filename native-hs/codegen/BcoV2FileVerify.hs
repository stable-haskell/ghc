-- SPDX-License-Identifier: Apache-2.0
-- | @bcov2-file-verify@: fail-closed file-boundary oracle for BCOv2 artifacts.
--
-- Reads one @.bcov2@ file, runs the shipping 'decodeBcoV2' path (which
-- replays header, section-directory, opcode and 'validateModule' checks),
-- and requires canonical re-encode byte identity. Any violation exits
-- nonzero after printing a single @DECODE-REJECT@ line; valid artifacts
-- print @ROUNDTRIP-OK@ with function and instruction counts.
module BcoV2FileVerify
  ( main
  , verifyBytesB3
  ) where

import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import BcoV2Ast (BcoV2Module (..), funCode)
import BcoV2Codec (decodeBcoV2, encodeBcoV2)

-- | Verify one artifact file end to end.
main :: IO ()
main = do
  args <- getArgs
  path <- case args of
    [p] -> pure p
    _ -> do
      hPutStrLn stderr "usage: bcov2-file-verify FILE.bcov2"
      exitFailure
  bs <- BS.readFile path
  case decodeBcoV2 bs of
    Left err -> reject ("decode: " ++ err)
    Right m ->
      if encodeBcoV2 m == bs
        then putStrLn ("ROUNDTRIP-OK funs=" ++ show (length (modFuns m))
                       ++ " instrs=" ++ show (sum (map (length . funCode) (modFuns m))))
        else reject "re-encode mismatch"

-- | Fail closed with a machine-greppable refusal line.
reject :: String -> IO a
reject msg = do
  hPutStrLn stderr ("DECODE-REJECT " ++ msg)
  exitFailure

-- Note [B3 BcoV2 HostVm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The BCOv2/HostVm slice walks (register census, pool/site indexing,
-- artifact framing, linking, dataflow verification, interpreter
-- root/heap scans, class-pool parsing, cabal condition evaluation,
-- and the ARM64 assembler) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, rebuilt
-- strict bytes per section, and concatenated subtrees with '(++)':
-- quadratic in the instruction, site, export, pool-entry, and
-- declaration counts. The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap' membership replaces the
-- seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated strict
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 BcoV2 HostVm Perf]).
--
-- This module contributes the file-boundary oracle: 'verifyBytesB3'
-- is the pure, single-materialization form of the @main@ roundtrip
-- gate (decode, then canonical re-encode identity), so harnesses can
-- pin the fail-closed boundary without process IO.

-- | Pure file-boundary gate: decode, then require canonical
-- re-encode byte identity, reporting function and instruction
-- counts. 'Left' on any decode failure or re-encode mismatch
-- (See Note [B3 BcoV2 HostVm Perf]).
verifyBytesB3 :: BS.ByteString -> Either String (Int, Int)
verifyBytesB3 bs = case decodeBcoV2 bs of
  Left err -> Left ("decode: " ++ err)
  Right m ->
    if encodeBcoV2 m == bs
      then Right (length (modFuns m), sum (map (length . funCode) (modFuns m)))
      else Left "re-encode mismatch"
