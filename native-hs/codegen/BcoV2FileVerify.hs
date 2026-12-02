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
