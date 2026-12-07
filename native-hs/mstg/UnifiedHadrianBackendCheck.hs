-- SPDX-License-Identifier: Apache-2.0
-- | Default-on Phase B2 integration gate for the unified backend graph.
--
-- The gate exercises 'GHC.Driver.Backend' side by side with the five
-- leaf legs: the registry rendering pins its golden, every leg parses
-- and resolves in-process, managed legs refuse @-C@\/@-S@, every leg
-- refuses @-prof@, and unknown names fail closed. It additionally
-- gates the unified @-f@ dispatch binding
-- ('UnifiedBackendPipeline.resolveBackendFlag' and
-- 'parseBackendTargetsStrict'): every GHC-compatible @-f@ switch
-- resolves to its leg, @-f@ spellings dispatch canonically alongside
-- names and targets, and duplicate or unknown @-f@ spellings fail
-- closed. It takes no arguments and needs no toolchain checkout:
-- every fixture is embedded, so the check is on by default wherever
-- the graph builds.
--
-- See Note [Unified Backend Registration] in GHC.Driver.Backend.
-- See Note [W190 Unified CLI Backend Cutover] in UnifiedCliFlags.
-- See Note [W190 Unified Backend Dispatch Cutover] in UnifiedBackendPipeline.
module Main (main) where

import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (nub)
import Data.Maybe (isJust, isNothing)
import GHC.Driver.Backend
  ( UnifiedBackend (..)
  , allBackends
  , backendEmitsSubprocess
  , backendManaged
  , backendName
  , backendRefusesFlag
  , backendTriple
  , isManagedBackend
  , parseBackend
  , renderRegistry
  , resolveBackendForTarget
  , selectBackend
  )
import qualified GHC.Driver.Backend.CLR as CLR
import qualified GHC.Driver.Backend.JVM as JVM
import qualified GHC.Driver.Backend.LLVM as LLVM
import qualified GHC.Driver.Backend.NCG as NCG
import qualified GHC.Driver.Backend.WasmGC as WasmGC
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import UnifiedBackendPipeline
  ( parseBackendTargetsStrict
  , resolveBackendFlag
  )

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(passed, failed) -> if ok then (passed + 1, failed) else (passed, failed + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  -- Regression: the registry rendering pins its golden exactly.
  check ref "golden-registry-render-exact" (renderRegistry == "clr,jvm,llvm,ncg,wasmgc")
  putStrLn ("key registry-render " ++ renderRegistry)
  -- Regression: exactly five legs are registered, no more, no fewer.
  check ref "golden-five-backends" (length allBackends == 5)
  putStrLn "key registry-backends 5"
  -- Regression: the registry agrees with the direct leaf surface.
  check ref "registry-agrees-with-leaves" $
    backendName BackendCLR == CLR.backendName
      && backendTriple BackendCLR == CLR.backendTriple
      && backendManaged BackendCLR == CLR.backendManaged
      && backendName BackendJVM == JVM.backendName
      && backendTriple BackendJVM == JVM.backendTriple
      && backendManaged BackendJVM == JVM.backendManaged
      && backendName BackendLLVM == LLVM.backendName
      && backendTriple BackendLLVM == LLVM.backendTriple
      && backendManaged BackendLLVM == LLVM.backendManaged
      && backendName BackendNCG == NCG.backendName
      && backendTriple BackendNCG == NCG.backendTriple
      && backendManaged BackendNCG == NCG.backendManaged
      && backendName BackendWasmGC == WasmGC.backendName
      && backendTriple BackendWasmGC == WasmGC.backendTriple
      && backendManaged BackendWasmGC == WasmGC.backendManaged
  -- Positive: parsing is deterministic across repeated runs.
  let once = map (parseBackend . backendName) allBackends
  check ref "determinism-twice-equal" (once == map (parseBackend . backendName) allBackends)
  -- Positive: every canonical name parses to its leg.
  check ref "parse-each-name" $
    map parseBackend ["clr", "jvm", "llvm", "ncg", "wasmgc"]
      == [Right BackendCLR, Right BackendJVM, Right BackendLLVM, Right BackendNCG, Right BackendWasmGC]
  -- Positive: every documented target spelling resolves to its leg.
  let targets =
        [ ("jvm25", BackendJVM)
        , ("jvm", BackendJVM)
        , ("clr10", BackendCLR)
        , ("clr", BackendCLR)
        , ("wasmgc", BackendWasmGC)
        , ("llvm-phaseB", BackendLLVM)
        , ("llvm", BackendLLVM)
        , ("aarch64-apple-darwin", BackendNCG)
        , ("ncg", BackendNCG)
        ]
  check ref "resolve-target-spellings" $
    and [resolveBackendForTarget spelling == Right leg | (spelling, leg) <- targets]
  -- Positive: in-process selection agrees with parsing on every leg.
  check ref "select-in-process" $
    and [selectBackend (backendName leg) == Right leg | leg <- allBackends]
  -- Positive: only the managed legs report managed.
  check ref "managed-classification" $
    isManagedBackend BackendJVM
      && isManagedBackend BackendCLR
      && isManagedBackend BackendWasmGC
      && not (isManagedBackend BackendNCG)
      && not (isManagedBackend BackendLLVM)
  -- Positive: every leg pins its canonical emission target label.
  check ref "triple-pins" $
    backendTriple BackendCLR == "clr-unknown-net10"
      && backendTriple BackendJVM == "jvm-unknown-java25"
      && backendTriple BackendLLVM == "llvm-bitcode"
      && backendTriple BackendNCG == "aarch64-apple-darwin"
      && backendTriple BackendWasmGC == "wasm32-wasi-wasmgc"
  -- Positive: no leg lowers through an external subprocess.
  check ref "subprocess-free" $
    and (map (not . backendEmitsSubprocess) allBackends)
      && not CLR.backendEmitsSubprocess
      && not JVM.backendEmitsSubprocess
      && not LLVM.backendEmitsSubprocess
      && not NCG.backendEmitsSubprocess
      && not WasmGC.backendEmitsSubprocess
  -- Positive: every leg owns a distinct emission target label.
  check ref "triples-distinct" (length (nub (map backendTriple allBackends)) == 5)
  -- Negative: unknown, empty, cased, and suffixed names fail closed.
  check ref "refuse-unknown-backends" $
    and [isLeft (parseBackend spelling) | spelling <- ["", "cuda", "JVM", "jvm25 ", "ncg\n"]]
  -- Negative: managed legs refuse -C/-S while native legs honor them.
  check ref "refuse-managed-stop-flags" $
    and [isJust (backendRefusesFlag leg stop) | leg <- [BackendJVM, BackendCLR, BackendWasmGC], stop <- ["-C", "-S"]]
      && and [isNothing (backendRefusesFlag leg stop) | leg <- [BackendNCG, BackendLLVM], stop <- ["-C", "-S"]]
  -- Negative: the vanilla legs refuse -prof (separate prof bindist).
  check ref "refuse-prof-vanilla" $
    and [isJust (backendRefusesFlag leg "-prof") | leg <- allBackends]
  -- Negative: unknown target spellings fail closed.
  check ref "refuse-unknown-targets" $
    and [isLeft (resolveBackendForTarget spelling) | spelling <- ["", "cuda", "JVM", "jvm25 "]]
  -- Negative guard: benign stop flags still pass on every leg.
  check ref "benign-flags-pass" $
    and [isNothing (backendRefusesFlag leg flag) | leg <- allBackends, flag <- ["-O1", "-no-link", "-i."]]
  -- Regression: the GHC-compatible @-f@ switches resolve through the
  -- dispatch binding (before this slice they reached no resolver and
  -- every @-f@ request failed).
  check ref "f-flag-resolve-each" $
    map resolveBackendFlag ["-fasm", "-fllvm", "-fjvm", "-fclr", "-fwasmgc"]
      == [ Right BackendNCG
         , Right BackendLLVM
         , Right BackendJVM
         , Right BackendCLR
         , Right BackendWasmGC
         ]
  -- Positive: @-f@ spellings dispatch canonically alongside backend
  -- names and target spellings, in stable registry order.
  check ref "f-flag-dispatch-canonical" $
    parseBackendTargetsStrict ["-fwasmgc", "jvm", "-fclr"]
      == Right [BackendCLR, BackendJVM, BackendWasmGC]
      && parseBackendTargetsStrict ["-fasm"] == Right [BackendNCG]
      && parseBackendTargetsStrict ["-fasm", "-fllvm"]
        == Right [BackendLLVM, BackendNCG]
      && parseBackendTargetsStrict ["-fjvm"] == parseBackendTargetsStrict ["jvm"]
      && parseBackendTargetsStrict ["-fjvm"]
        == parseBackendTargetsStrict ["jvm25"]
  -- Negative: duplicate @-f@ legs (including cross-spelling aliases)
  -- and unknown @-f@ spellings fail closed.
  check ref "refuse-f-duplicates-unknown" $
    and
      [ isLeft (parseBackendTargetsStrict request)
      | request <-
          [ ["-fjvm", "jvm"]
          , ["-fjvm", "jvm25"]
          , ["-fasm", "ncg"]
          , ["-fwasmgc", "wasmgc"]
          , ["-fllvm", "llvm-phaseB"]
          , ["-ffoo"]
          , ["-f"]
          , ["-fvia-c"]
          ]
      ]
      && and [isLeft (resolveBackendFlag spelling) | spelling <- ["", "-f", "-ffoo", "-FJVM"]]
  (passed, failed) <- readIORef ref
  let total = passed + failed
  putStrLn ("unified-hadrian-backend: " ++ show passed ++ "/" ++ show total ++ " legs green")
  if failed == 0
    then return ()
    else exitWith (ExitFailure 1)
