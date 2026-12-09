-- SPDX-License-Identifier: Apache-2.0
-- | Default-on gate for the Phase B2b @LLVM@/@NCG@/registry hooks
-- (Goal 0037).
--
-- Exercises the in-process descriptors end to end: canonical level
-- and architecture spellings, default configuration validation, the
-- deterministic pipeline golden bytes, registry negotiation with its
-- plan golden bytes, order independence, cross-compilation marking,
-- the strict codegen-selector gates, and every fail-closed refusal.
-- Takes no arguments; object files stay in a temporary directory
-- (see the @test_goal0037_w255_llvm_ncg_hooks_triad@ companion). Any
-- failed leg prints @\<leg\>-FAILED@ and exits nonzero.
module Main (main) where

import GHC.Driver.Backend.LLVM
  ( LlvmBackendConfig (..)
  , LlvmOptLevel (LlvmO2)
  , checkLlvmArgv
  , defaultLlvmBackendConfig
  , llvmUsesHadrian
  , parseLlvmOptLevel
  , renderLlvmPipeline
  , supportedLlvmOptFlags
  , validateLlvmBackendConfig
  )
import GHC.Driver.Backend.NCG
  ( NcgArch (..)
  , NcgBackendConfig (..)
  , checkNcgArgv
  , defaultNcgBackendConfig
  , ncgArchName
  , ncgUsesHadrian
  , parseNcgArch
  , renderNcgPipeline
  , supportedNcgArchs
  , validateNcgBackendConfig
  )
import GHC.Driver.Backend.Registry
  ( BackendLeg (..)
  , NegotiatedTarget (negotiatedCross)
  , backendLegIsManaged
  , backendLegName
  , negotiateTargets
  , parseBackendLeg
  , registryUsesHadrian
  , renderNegotiatedTarget
  )
import System.Exit (exitFailure)

-- | Assert a positive leg: print @<leg\>-ok@, or @<leg\>-FAILED@ and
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

-- | An invalid @LLVM@ configuration: architecture outside the closed
-- leg set.
badLlvmArchConfig :: LlvmBackendConfig
badLlvmArchConfig =
  LlvmBackendConfig
    { llvmConfigOptLevel = LlvmO2
    , llvmConfigTriple = "mips-unknown-elf"
    , llvmConfigPic = True
    }

-- | An invalid @LLVM@ configuration: empty triple.
emptyLlvmTripleConfig :: LlvmBackendConfig
emptyLlvmTripleConfig =
  LlvmBackendConfig
    { llvmConfigOptLevel = LlvmO2
    , llvmConfigTriple = ""
    , llvmConfigPic = True
    }

-- | An invalid @NCG@ configuration: the triple opens with an
-- architecture disagreeing with the configured leg member.
mismatchNcgConfig :: NcgBackendConfig
mismatchNcgConfig =
  NcgBackendConfig
    { ncgConfigArch = NcgAArch64
    , ncgConfigTriple = "x86_64-apple-darwin"
    , ncgConfigPic = True
    , ncgConfigSmp = True
    }

-- | Pinned pipeline bytes of the default @LLVM@ configuration.
expectedLlvmPipeline :: String
expectedLlvmPipeline = "llvm-pipeline opt=2 triple=aarch64-apple-darwin pic=true"

-- | Pinned pipeline bytes of the default @NCG@ configuration.
expectedNcgPipeline :: String
expectedNcgPipeline =
  "ncg-pipeline arch=aarch64 triple=aarch64-apple-darwin pic=true smp=true"

-- | Pinned plan bytes for @["jvm", "llvm"]@ on
-- @aarch64-apple-darwin@ with @["smp"]@: fixed field order with
-- canonical leg order.
expectedPlan :: String
expectedPlan =
  "target-registry-version: 1\n"
    ++ "legs: llvm jvm\n"
    ++ "triple: aarch64-apple-darwin\n"
    ++ "cross: false\n"
    ++ "features: smp\n"

main :: IO ()
main = do
  mapM_
    putStrLn
    [ "registry-leg "
        ++ backendLegName leg
        ++ " managed="
        ++ show (backendLegIsManaged leg)
    | leg <- [NcgLeg, LlvmLeg, JvmLeg, ClrLeg, WasmGcLeg]
    ]
  check
    "llvm-opt-levels"
    (supportedLlvmOptFlags == ["0", "1", "2", "3"])
  check
    "ncg-arch-canonical"
    (map ncgArchName [NcgAArch64, NcgX86_64] == supportedNcgArchs)
  check
    "default-configs-valid"
    ( validateLlvmBackendConfig defaultLlvmBackendConfig
        == Right defaultLlvmBackendConfig
        && validateNcgBackendConfig defaultNcgBackendConfig
          == Right defaultNcgBackendConfig
    )
  case renderLlvmPipeline defaultLlvmBackendConfig of
    Left err -> do
      putStrLn ("llvm-pipeline-golden-FAILED: " ++ err)
      exitFailure
    Right text -> do
      putStrLn text
      check "llvm-pipeline-golden" (text == expectedLlvmPipeline)
  case renderNcgPipeline defaultNcgBackendConfig of
    Left err -> do
      putStrLn ("ncg-pipeline-golden-FAILED: " ++ err)
      exitFailure
    Right text -> do
      putStrLn text
      check "ncg-pipeline-golden" (text == expectedNcgPipeline)
  let planFwd =
        negotiateTargets
          "aarch64-apple-darwin"
          ["jvm", "llvm"]
          "aarch64-apple-darwin"
          ["smp"]
      planRev =
        negotiateTargets
          "aarch64-apple-darwin"
          ["llvm", "jvm"]
          "aarch64-apple-darwin"
          ["smp"]
  check "registry-order-independent" (planFwd == planRev)
  case planFwd of
    Left err -> do
      putStrLn ("registry-plan-golden-FAILED: " ++ err)
      exitFailure
    Right plan -> do
      putStr (renderNegotiatedTarget plan)
      check "registry-plan-golden" (renderNegotiatedTarget plan == expectedPlan)
  let sameTarget =
        negotiateTargets
          "aarch64-apple-darwin"
          ["llvm"]
          "aarch64-apple-darwin"
          []
      crossTarget =
        negotiateTargets
          "x86_64-pc-linux-gnu"
          ["llvm"]
          "aarch64-apple-darwin"
          []
  case (sameTarget, crossTarget) of
    (Right same, Right cross) ->
      check
        "registry-cross-detected"
        (not (negotiatedCross same) && negotiatedCross cross)
    _ -> do
      putStrLn "registry-cross-detected-FAILED"
      exitFailure
  check
    "llvm-argv-accept"
    (checkLlvmArgv ["-fllvm", "-O2"] == Right ())
  check
    "ncg-argv-accept"
    (checkNcgArgv ["-fasm"] == Right ())
  check
    "managed-legs"
    (map backendLegIsManaged [NcgLeg, LlvmLeg, JvmLeg, ClrLeg, WasmGcLeg]
      == [False, False, True, True, True])
  check
    "in-process-legs"
    (not llvmUsesHadrian && not ncgUsesHadrian && not registryUsesHadrian)
  checkLeft "refuse-unknown-leg" (parseBackendLeg "cobol")
  checkLeft
    "refuse-empty-legs"
    (negotiateTargets "aarch64-apple-darwin" [] "aarch64-apple-darwin" [])
  checkLeft
    "refuse-duplicate-legs"
    (negotiateTargets "aarch64-apple-darwin" ["llvm", "llvm"] "aarch64-apple-darwin" [])
  checkLeft
    "refuse-bad-triple"
    (negotiateTargets "aarch64-apple-darwin" ["llvm"] "x86_64" [])
  checkLeft
    "refuse-empty-triple-part"
    (negotiateTargets "aarch64-apple-darwin" ["llvm"] "aarch64--darwin" [])
  checkLeft
    "refuse-host-triple"
    (negotiateTargets "bogus" ["llvm"] "aarch64-apple-darwin" [])
  checkLeft "refuse-ncg-arch" (parseNcgArch "mips")
  checkLeft
    "refuse-ncg-triple-mismatch"
    (validateNcgBackendConfig mismatchNcgConfig)
  checkLeft
    "refuse-llvm-arch"
    (validateLlvmBackendConfig badLlvmArchConfig)
  checkLeft
    "refuse-llvm-empty-triple"
    (validateLlvmBackendConfig emptyLlvmTripleConfig)
  checkLeft "refuse-llvm-asm-flag" (checkLlvmArgv ["-fllvm", "-fasm"])
  checkLeft "refuse-llvm-lax" (checkLlvmArgv ["-O2"])
  checkLeft "refuse-ncg-llvm-flag" (checkNcgArgv ["-fasm", "-fllvm"])
  checkLeft "refuse-ncg-lax" (checkNcgArgv [])
  checkLeft
    "refuse-dynamic-on-jvm"
    (negotiateTargets "aarch64-apple-darwin" ["jvm"] "aarch64-apple-darwin" ["dynamic"])
  checkLeft
    "refuse-pic-on-wasmgc"
    (negotiateTargets "aarch64-apple-darwin" ["wasmgc"] "aarch64-apple-darwin" ["pic"])
  checkLeft
    "refuse-profiling-on-clr"
    (negotiateTargets "aarch64-apple-darwin" ["clr"] "aarch64-apple-darwin" ["profiling"])
  checkLeft
    "refuse-smp-on-wasmgc"
    (negotiateTargets "aarch64-apple-darwin" ["wasmgc"] "aarch64-apple-darwin" ["smp"])
  checkLeft
    "refuse-unknown-feature"
    (negotiateTargets "aarch64-apple-darwin" ["llvm"] "aarch64-apple-darwin" ["turbo"])
  checkLeft "refuse-bad-opt-level" (parseLlvmOptLevel "9")
  putStrLn "ALL GREEN (32 legs)"
