-- SPDX-License-Identifier: Apache-2.0
-- | Shared kernel preparation for the phase-2 benchmark runner and
-- verification suite: merge, optimize, link, verify and simulate one
-- kernel at one optimization level with fully deterministic results.
module WasmGcBenchRun
  ( Prepared (..)
  , prepareKernel
  , optPrepare
  , evalIntegers
  ) where

import Data.ByteString (ByteString)

import MstgAst (MstgModule, wasmGcProfile)
import MstgEval (EvalValue (..), evalModule)
import MstgLint (lintErrors)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import WasmGcBenchCorpus (BenchKernel (..))
import WasmGcMultiLinker (linkWasmModulesWith, mergeMstgModules)
import WasmGcPhase2Emitter (Phase2Result (..), compilePhase2)
import WasmGcPhase2Sim
import WasmGcPhase2Verifier (Phase2Summary, decodePhase2Module, verifyPhase2Bytes)
import WasmGcTailAndWasiAst (Phase2Config, Phase2Module (..), defaultPhase2Config, wasiPhase2Config)

-- | Everything the bench and check need for one kernel at one
-- optimization level.
data Prepared = Prepared
  { prepOptMod :: MstgModule
  , prepBytes :: ByteString
  , prepPhase2 :: Phase2Module
  , prepSummary :: Phase2Summary
  , prepOutcome :: Phase2Outcome
  , prepEval :: [Integer]
  } deriving (Eq, Show)

-- | Run the 0-pass (lint only) or 6-pass ('defaultPipeline')
-- optimizer. Anything else fails closed.
optPrepare :: Int -> MstgModule -> Either String MstgModule
optPrepare 0 mod_ = case lintErrors mod_ of
  [] -> Right mod_
  errs -> Left ("lint: " ++ show errs)
optPrepare 6 mod_ =
  case runMstgPipeline (defaultOptEnv wasmGcProfile) defaultPipeline mod_ of
    Left errs -> Left ("opt6: " ++ show errs)
    Right mod2 -> Right mod2
optPrepare n _ = Left ("unsupported opt level: " ++ show n ++ " (want 0 or 6)")

-- | Project an evaluator value to integer results (every kernel
-- returns a single @i64@).
evalIntegers :: EvalValue -> Either String [Integer]
evalIntegers (VInt n) = Right [n]
evalIntegers other = Left ("non-integer evaluator result: " ++ show other)

-- | Kernel phase-2 configuration: the WASI bridge for WASI kernels,
-- plain emission otherwise.
kernelConfig :: BenchKernel -> Phase2Config
kernelConfig kern
  | bkWasi kern = wasiPhase2Config
  | otherwise = defaultPhase2Config

-- | Prepare one kernel at one optimization level: merge the module
-- family, optimize, link (multi-module families go through
-- 'linkWasmModulesWith', single modules through 'compilePhase2'),
-- verify the bytes, simulate the bytes and evaluate the source.
prepareKernel :: BenchKernel -> Int -> Either String Prepared
prepareKernel kern passes = do
  merged <- mergeMstgModules (bkModules kern)
  optMod <- optPrepare passes merged
  (pm, bytes) <- buildBytes kern optMod
  summary <- verifyPhase2Bytes bytes
  let simCfg = defaultSimConfig {scWasiStdout = bkWasi kern}
  outcome <- runPhase2Bytes simCfg bytes (bkArgs kern)
  evalVal <- case evalModule optMod (bkEntry kern) (map VInt (bkArgs kern)) of
    Left err -> Left (show err)
    Right v -> Right v
  ints <- evalIntegers evalVal
  Right
    (Prepared optMod bytes pm summary outcome ints)
  where
    buildBytes kernel optMod
      | length (bkModules kernel) > 1 = do
          bytes <- linkWasmModulesWith [optMod] (bkEntry kernel) (kernelConfig kernel)
          pm <- decodePhase2Module bytes
          Right (pm, bytes)
      | otherwise = do
          result <- compilePhase2 wasmGcProfile optMod (bkEntry kernel) (kernelConfig kernel)
          Right (prModule result, prBytes result)
