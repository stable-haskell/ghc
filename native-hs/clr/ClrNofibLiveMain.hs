-- SPDX-License-Identifier: Apache-2.0
-- | Live-bundle emitter for the 'ClrNofibHarness' corpus.
--
-- Writes, per kernel, @<app>.dll@ (runnable console assembly via
-- 'ClrNofibLiveExe'), @<app>.runtimeconfig.json@ (.NET 10),
-- @native-<app>.hs@ (standalone oracle compiled with native @ghc@),
-- and @<app>.expected@ (exact expected console stdout) into @--out@.
-- A live campaign then runs @dotnet <app>.dll@ and the native binary
-- and diffs both outputs byte-for-byte against @<app>.expected@.
--
-- Usage: @ClrNofibLiveMain --out DIR@.
module Main (main) where

import qualified Data.ByteString as BS
import ClrNofibHarness (nofibKernels)
import ClrNofibLiveExe (LiveBundle (..), emitLiveBundle)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  outDir <- case args of
    ["--out", dir] -> return dir
    _ -> do
      hPutStrLn stderr "usage: ClrNofibLiveMain --out DIR"
      exitFailure
  createDirectoryIfMissing True outDir
  bad <- emitAll outDir
  if bad == 0
    then do
      putStrLn ("CLR-NOFIB-LIVE-EMIT kernels=" ++ show (length nofibKernels)
        ++ " failures=0")
      exitSuccess
    else do
      hPutStrLn stderr ("CLR-NOFIB-LIVE-EMIT failures=" ++ show bad)
      exitFailure

emitAll :: FilePath -> IO Int
emitAll outDir = go nofibKernels 0
  where
    go [] bad = return bad
    go (kernel : rest) bad = case emitLiveBundle kernel of
      Left why -> do
        hPutStrLn stderr ("CLR-NOFIB-LIVE-EMIT " ++ why)
        go rest (bad + 1)
      Right bundle -> do
        BS.writeFile (outDir </> lbApp bundle ++ ".dll") (lbDll bundle)
        writeFile (outDir </> lbApp bundle ++ ".runtimeconfig.json")
          (lbRuntimeConfig bundle)
        writeFile (outDir </> ("native-" ++ lbApp bundle ++ ".hs"))
          (lbNativeSrc bundle)
        writeFile (outDir </> lbApp bundle ++ ".expected")
          (lbExpectedStdout bundle)
        putStrLn ("EMIT " ++ lbApp bundle
          ++ " dllBytes=" ++ show (BS.length (lbDll bundle))
          ++ " expected=" ++ compact (lbExpectedStdout bundle))
        go rest bad
    compact s = case lines s of
      (first : _) -> first
      [] -> ""
