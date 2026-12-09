-- SPDX-License-Identifier: Apache-2.0
-- | Default-on gate for the Phase E3 unified target-profile contract
-- (@GHC.Driver.Backend.TargetProfile@, Goal 0037).
--
-- Exercises the in-process contract end to end: canonical profile
-- rows (triple, object format, linker hook per leg), order
-- independence, @--target@ spellings, backend/target agreement
-- selection, the in-process witness, and every fail-closed refusal.
-- Takes no arguments; object files stay in a temporary directory
-- (see the @test_goal0037_w258_backend_targets_triad@ companion).
-- Any failed leg prints @\<leg\>-FAILED@ and exits nonzero.
module Main (main) where

import GHC.Driver.Backend.JVM (BackendKind (..))
import GHC.Driver.Backend.TargetProfile
  ( checkBackendTargetCombo
  , parseTargetSpelling
  , renderTargetProfiles
  , selectLoweringTarget
  , targetProfileRow
  , targetProfileUsesHadrian
  )
import System.Exit (exitFailure)

-- | Assert a positive leg: print @<leg>-ok@, or @<leg>-FAILED@ and
-- exit nonzero.
check :: String -> Bool -> IO ()
check leg True = putStrLn (leg ++ "-ok")
check leg False = do
  putStrLn (leg ++ "-FAILED")
  exitFailure

-- | Assert a refusal leg: the value must be 'Left'.
checkLeft :: String -> Either String value -> IO ()
checkLeft leg result = case result of
  Left _ -> putStrLn (leg ++ "-ok")
  Right _ -> do
    putStrLn (leg ++ "-FAILED")
    exitFailure

-- | 'True' when a spelling selects its own leg on both sides.
selectsOwnLeg :: String -> Bool
selectsOwnLeg spelling =
  selectLoweringTarget spelling spelling == parseTargetSpelling spelling

-- | Pinned profile bytes of all five legs in canonical registry
-- order: name, @INV-COMP-003@ triple, object format, linker hook.
expectedProfiles :: String
expectedProfiles =
  "ncg  aarch64-apple-darwin  o  cc\n"
    ++ "llvm  llvm-bitcode  bc  llvm-link\n"
    ++ "jvm  jvm-unknown-java25  class  jar\n"
    ++ "clr  clr-unknown-clr10  il  ilasm\n"
    ++ "wasmgc  wasm32-unknown-wasmgc  wasm  wasm-ld\n"

main :: IO ()
main = do
  mapM_
    (putStrLn . targetProfileRow)
    [NCG, LLVM, JVM, CLR, WasmGC]
  let forward = renderTargetProfiles [NCG, LLVM, JVM, CLR, WasmGC]
      reversed = renderTargetProfiles [WasmGC, CLR, JVM, LLVM, NCG]
  putStr forward
  check "profiles-canonical" (forward == expectedProfiles)
  check "profiles-order-independent" (forward == reversed)
  check
    "target-spellings"
    ( map parseTargetSpelling ["ncg", "llvm", "jvm", "clr", "wasmgc"]
        == [Right NCG, Right LLVM, Right JVM, Right CLR, Right WasmGC]
    )
  check
    "select-agree"
    (all selectsOwnLeg ["ncg", "llvm", "jvm", "clr", "wasmgc"])
  check "in-process-profile" (not targetProfileUsesHadrian)
  checkLeft "refuse-unknown-target" (parseTargetSpelling "cobol")
  checkLeft "refuse-empty-target" (parseTargetSpelling "")
  checkLeft "refuse-target-alias" (parseTargetSpelling "jvm25")
  checkLeft
    "refuse-unknown-backend"
    (selectLoweringTarget "cobol" "jvm")
  checkLeft "refuse-empty-backend" (selectLoweringTarget "" "jvm")
  checkLeft
    "refuse-empty-select-target"
    (selectLoweringTarget "jvm" "")
  checkLeft
    "refuse-mismatch-jvm-llvm"
    (selectLoweringTarget "jvm" "llvm")
  checkLeft
    "refuse-mismatch-ncg-wasmgc"
    (selectLoweringTarget "ncg" "wasmgc")
  checkLeft
    "refuse-mismatch-combo"
    (checkBackendTargetCombo CLR JVM)
  putStrLn "ALL GREEN TARGET PROFILE (14 legs)"
