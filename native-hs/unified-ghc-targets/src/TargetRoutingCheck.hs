-- SPDX-License-Identifier: Apache-2.0
-- | Default-on gate for the Phase E3 unified target-lowering router
-- (@GHC.Driver.Backend.TargetRouting@, Goal 0037).
--
-- Exercises the in-process router end to end: canonical
-- routing-profile rows (triple, object format, linker hook per leg),
-- @--target@ spellings, agreed routings with their deterministic
-- lowering golden bytes, every-leg canonical routing, the
-- in-process witness, and every fail-closed refusal. Takes no
-- arguments; object files stay in a temporary directory (see the
-- @test_goal0037_w258_backend_targets_triad@ companion). Any failed
-- leg prints @\<leg\>-FAILED@ and exits nonzero.
module Main (main) where

import GHC.Driver.Backend.Registry (BackendLeg (..))
import GHC.Driver.Backend.TargetRouting
  ( parseRoutingTarget
  , renderRoutedLowering
  , routeTargetLowering
  , routingProfileRow
  , targetRoutingUsesHadrian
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

-- | 'True' when a backend/target/triple row routes cleanly.
isRouteOk :: (String, String, String) -> Bool
isRouteOk (backend, target, triple) =
  case routeTargetLowering backend target triple of
    Right _ -> True
    Left _ -> False

-- | Every leg routed to its canonical triple.
canonicalRoutes :: [(String, String, String)]
canonicalRoutes =
  [ ("ncg", "ncg", "aarch64-apple-darwin")
  , ("llvm", "llvm", "aarch64-apple-darwin")
  , ("jvm", "jvm", "jvm-unknown-java25")
  , ("clr", "clr", "clr-unknown-clr10")
  , ("wasmgc", "wasmgc", "wasm32-unknown-wasmgc")
  ]

-- | Pinned routing-profile bytes of all five legs: name,
-- @INV-COMP-003@ triple, object format, linker hook.
expectedRoutingRows :: String
expectedRoutingRows =
  "ncg  aarch64-apple-darwin  o  cc\n"
    ++ "llvm  llvm-bitcode  bc  llvm-link\n"
    ++ "jvm  jvm-unknown-java25  class  jar\n"
    ++ "clr  clr-unknown-clr10  il  ilasm\n"
    ++ "wasmgc  wasm32-unknown-wasmgc  wasm  wasm-ld\n"

-- | Pinned lowering bytes for @llvm@ on @aarch64-apple-darwin@.
expectedLlvmLowering :: String
expectedLlvmLowering =
  "routed-target-version: 1\n"
    ++ "leg: llvm\n"
    ++ "triple: aarch64-apple-darwin\n"
    ++ "object-format: bc\n"
    ++ "linker-hook: llvm-link\n"

-- | Pinned lowering bytes for @jvm@ on @jvm-unknown-java25@.
expectedJvmLowering :: String
expectedJvmLowering =
  "routed-target-version: 1\n"
    ++ "leg: jvm\n"
    ++ "triple: jvm-unknown-java25\n"
    ++ "object-format: class\n"
    ++ "linker-hook: jar\n"

main :: IO ()
main = do
  mapM_
    (putStrLn . routingProfileRow)
    [NcgLeg, LlvmLeg, JvmLeg, ClrLeg, WasmGcLeg]
  let rows = unlines (map routingProfileRow [NcgLeg, LlvmLeg, JvmLeg, ClrLeg, WasmGcLeg])
  putStr rows
  check "routing-rows-canonical" (rows == expectedRoutingRows)
  check
    "routing-target-spellings"
    ( map parseRoutingTarget ["ncg", "llvm", "jvm", "clr", "wasmgc"]
        == [Right NcgLeg, Right LlvmLeg, Right JvmLeg, Right ClrLeg, Right WasmGcLeg]
    )
  case routeTargetLowering "llvm" "llvm" "aarch64-apple-darwin" of
    Left err -> do
      putStrLn ("route-llvm-golden-FAILED: " ++ err)
      exitFailure
    Right routed -> do
      putStr (renderRoutedLowering routed)
      check "route-llvm-golden" (renderRoutedLowering routed == expectedLlvmLowering)
  case routeTargetLowering "jvm" "jvm" "jvm-unknown-java25" of
    Left err -> do
      putStrLn ("route-jvm-golden-FAILED: " ++ err)
      exitFailure
    Right routed -> do
      putStr (renderRoutedLowering routed)
      check "route-jvm-golden" (renderRoutedLowering routed == expectedJvmLowering)
  check "route-every-leg-canonical" (all isRouteOk canonicalRoutes)
  check "in-process-routing" (not targetRoutingUsesHadrian)
  checkLeft "refuse-unknown-routing-target" (parseRoutingTarget "cobol")
  checkLeft "refuse-empty-routing-target" (parseRoutingTarget "")
  checkLeft "refuse-routing-alias" (parseRoutingTarget "jvm25")
  checkLeft
    "refuse-unknown-routing-backend"
    (routeTargetLowering "cobol" "llvm" "aarch64-apple-darwin")
  checkLeft
    "refuse-routing-mismatch"
    (routeTargetLowering "jvm" "llvm" "aarch64-apple-darwin")
  checkLeft
    "refuse-routing-mismatch-native"
    (routeTargetLowering "ncg" "wasmgc" "aarch64-apple-darwin")
  checkLeft
    "refuse-routing-triple"
    (routeTargetLowering "llvm" "llvm" "x86_64")
  checkLeft
    "refuse-routing-label-triple"
    (routeTargetLowering "llvm" "llvm" "llvm-bitcode")
  checkLeft
    "refuse-routing-arch"
    (routeTargetLowering "ncg" "ncg" "mips-unknown-elf")
  checkLeft
    "refuse-routing-empty-backend"
    (routeTargetLowering "" "llvm" "aarch64-apple-darwin")
  putStrLn "ALL GREEN TARGET ROUTING (16 legs)"
