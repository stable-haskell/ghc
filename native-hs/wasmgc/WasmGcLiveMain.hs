-- SPDX-License-Identifier: Apache-2.0
-- | Live wasmtime-47 campaign CLI.
--
-- Runs every Phase-2 single/multi-module WasmGC kernel, all canonical
-- bench cells, and all NoFib kernels LIVE on wasmtime 47.0.3, then
-- writes the dashboard-compatible bench and NoFib JSON summaries.
--
-- Usage:
-- @
-- WasmGcLiveMain --bench-json-out BENCH --nofib-json-out NOFIB [--workdir DIR]
-- WasmGcLiveMain --emit-only DIR
-- WasmGcLiveMain --list
-- @
module Main where

import Control.Exception (IOException, catch)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import WasmGcLiveBenchCorpus (cellId, cellNativeMain, liveBenchCells)
import WasmGcLiveJson (renderBenchSummaryLive, renderNofibPayloadLive)
import WasmGcLiveNofibCorpus (liveNofibKernels, lnkBenchmark, lnkNativeHs)
import WasmGcLiveRunner
  ( LiveConfig (..)
  , allKernels
  , cellKernel
  , defaultLiveConfig
  , emitKernelWasm
  , nofibKernelOf
  , runBenchCampaign
  , runConstantStackProof
  , runMultiModule
  , runNofibCampaign
  , slugOf
  , writeOracleSource
  )
import WasmGcLiveWasiEmitter (liveKernelProgramName, multiModulePair)
import qualified Data.ByteString as BS

-- | Parsed command line.
data Options
  = OptRun FilePath FilePath FilePath
  | OptEmitOnly FilePath
  | OptList
  deriving (Eq, Show)

-- | Usage text.
usage :: String
usage = unlines
  [ "usage:"
  , "  WasmGcLiveMain --bench-json-out BENCH --nofib-json-out NOFIB [--workdir DIR]"
  , "  WasmGcLiveMain --emit-only DIR"
  , "  WasmGcLiveMain --list"
  ]

-- | Parse @getArgs@ or fail with usage.
parseArgs :: [String] -> IO Options
parseArgs args = go args Nothing Nothing Nothing
  where
    go :: [String] -> Maybe FilePath -> Maybe FilePath -> Maybe FilePath -> IO Options
    go [] (Just b) (Just n) work =
      return (OptRun b n (maybe "work-live" id work))
    go [] _ _ _ = fail usage
    go ("--bench-json-out" : p : rest) _ n w = go rest (Just p) n w
    go ("--nofib-json-out" : p : rest) b _ w = go rest b (Just p) w
    go ("--workdir" : p : rest) b n _ = go rest b n (Just p)
    go ("--emit-only" : p : []) _ _ _ = return (OptEmitOnly p)
    go ("--list" : []) _ _ _ = return OptList
    go _ _ _ _ = fail usage

-- Note [B3 WasmGC Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The campaign notes thread (@++@) through path, count and label
-- fragments per message. The B3 twin 'countNoteB3' threads a 'ShowS'
-- difference list through one pass, so each note renders in O(N) with
-- byte-identical bytes (See Note [B3 WasmGC Runner Perf]).

-- | Progress note on stderr (unbuffered, survives long campaigns).
note :: String -> IO ()
note = hPutStrLn stderr

-- | B3 twin of the @wrote <path> (<n> <label>)@ note shape: one
-- 'ShowS' pass, byte-identical output
-- (See Note [B3 WasmGC Runner Perf]).
countNoteB3 :: FilePath -> Int -> String -> String
countNoteB3 path n label =
  (showString "wrote " . showString path . showString " (" . shows n . showString " " . showString label . showChar ')') ""

-- | Full live campaign writing both JSON summaries.
runCampaign :: LiveConfig -> FilePath -> FilePath -> IO ()
runCampaign cfg benchOut nofibOut = do
  createDirectoryIfMissing True (cfgWorkdir cfg)
  multiMsg <- runMultiModule cfg
  note multiMsg
  stackMsg <- runConstantStackProof cfg
  note stackMsg
  benchCells <- runBenchCampaign cfg
  writeFile benchOut (renderBenchSummaryLive (cfgHost cfg) benchCells ++ "\n")
  note (countNoteB3 benchOut (length benchCells) "cells")
  nofibResults <- runNofibCampaign cfg
  writeFile nofibOut (renderNofibPayloadLive (cfgHost cfg) nofibResults ++ "\n")
  note (countNoteB3 nofibOut (length nofibResults) "results")

-- | Emit every binary and oracle source without executing anything.
emitOnly :: LiveConfig -> IO ()
emitOnly cfg = do
  createDirectoryIfMissing True (cfgWorkdir cfg)
  mapM_ emitKernel allKernels
  mapM_ emitCell liveBenchCells
  mapM_ emitNofib liveNofibKernels
  let (lib, app) = multiModulePair
      dir = cfgWorkdir cfg ++ "/multimod"
  createDirectoryIfMissing True dir
  BS.writeFile (dir ++ "/lib.wasm") lib
  BS.writeFile (dir ++ "/app.wasm") app
  putStrLn ("emit-only: " ++ cfgWorkdir cfg)
  where
    emitKernel k = do
      let dir = cfgWorkdir cfg ++ "/kernels"
      _ <- emitKernelWasm cfg dir k
      return ()
    emitCell cell = do
      let dir = cfgWorkdir cfg ++ "/bench-" ++ slugOf (cellId cell)
      createDirectoryIfMissing True dir
      case cellKernel cell of
        Just k -> do
          _ <- emitKernelWasm cfg dir k
          writeOracleSource dir (cellNativeMain cell)
          return ()
        Nothing -> fail ("emit-only: no kernel for cell " ++ cellId cell)
    emitNofib kernel = do
      let dir = cfgWorkdir cfg ++ "/nofib-" ++ slugOf (lnkBenchmark kernel)
      createDirectoryIfMissing True dir
      case nofibKernelOf kernel of
        Just k -> do
          _ <- emitKernelWasm cfg dir k
          writeOracleSource dir (lnkNativeHs kernel)
          return ()
        Nothing -> fail ("emit-only: no kernel for nofib " ++ lnkBenchmark kernel)

-- | Print the campaign inventory.
listInventory :: IO ()
listInventory = do
  putStrLn ("kernels (" ++ show (length allKernels) ++ "):")
  mapM_ (putStrLn . ("  " ++) . liveKernelProgramName) allKernels
  putStrLn ("bench cells (" ++ show (length liveBenchCells) ++ "):")
  mapM_ (putStrLn . ("  " ++) . cellId) liveBenchCells
  putStrLn ("nofib kernels (" ++ show (length liveNofibKernels) ++ "):")
  mapM_ (putStrLn . ("  " ++) . lnkBenchmark) liveNofibKernels

-- | Top-level failure handler: report and exit non-zero.
handler :: IOException -> IO ()
handler e = do
  hPutStrLn stderr ("WasmGcLiveMain: FAIL: " ++ show e)
  exitFailure

-- | Entry point.
main :: IO ()
main = catch run handler
  where
    run :: IO ()
    run = do
      hSetBuffering stdout LineBuffering
      hSetBuffering stderr LineBuffering
      opts <- getArgs >>= parseArgs
      case opts of
        OptList -> listInventory
        OptEmitOnly dir -> emitOnly (defaultLiveConfig dir)
        OptRun benchOut nofibOut work ->
          runCampaign (defaultLiveConfig work) benchOut nofibOut
