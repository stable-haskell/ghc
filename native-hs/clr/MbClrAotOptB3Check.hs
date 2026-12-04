-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification for the @mb-clr-aot-opt-b3@ slice:
-- B3 NativeAOT\/ILC compilation and runner optimizations.
--
-- The slice adds four general-purpose, benchmark-agnostic
-- optimizations (INV-QUAL-006: no benchmark-name special-casing):
--
-- * 'ClrTargetInfo.clrTargetTripleFor' \/ 'clrValidateTriple': total
--   bindist triple selection plus a fail-closed target-triple gate
--   (host triples never pass as the CLR target);
-- * 'ClrIlcPipeline.rootDescriptorXmlB3': hot closures keep
--   @Preserve="all"@ (See Note [B3 Cold-Trimmed Roots] in 'ClrIlcPipeline'),
--   cold closures drop to code-only roots, trimming cold
--   reflection\/stack-trace retention through @--trimmode:full@;
-- * 'ClrIlcPipeline.ilcResponseFileChecked',
--   'nativeLinkerRspChecked', 'confineIlcInputs', and
--   'verifyIlcResponseFile': fail-closed, deterministic response-file
--   emission (empty app names, absolute paths, @..@ escapes, and
--   remote URLs are refused);
-- * 'ClrTelemetryProfiler.profileKernelOnce': one shared
--   verification (See Note [B3 Single-Verify Telemetry] in 'ClrTelemetryProfiler')
--   threaded through 'resolveEntryMethodIn',
--   'oracleKernelValueIn', and 'staticMetricsIn' instead of two
--   profiler-owned full parses per kernel per pass level;
-- * 'ClrLiveRunner.meanNsChecked', 'ratioChecked', and
--   'validateBenchCell': fail-closed timing statistics and dashboard
--   cell gates (empty\/non-finite\/negative samples refused, stored
--   ratios and classifications cross-checked).
--
-- Every leg prints @Pass@\/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: regression pins (new shapes present, value-identical to the
-- pre-slice paths), positive pins (valid general, boundary, and
-- real-corpus inputs), and negative pins (corrupt\/out-of-contract
-- inputs fail closed deterministically).
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers -package directory -package filepath \
-- >   -inative-hs/clr -inative-hs/mstg -inative-hs/jstg \
-- >   -inative-hs/codegen \
-- >   -main-is Main native-hs/clr/MbClrAotOptB3Check.hs \
-- >   -outputdir <work>/obj -o <work>/mb-clr-aot-opt-b3-check
-- (the enforced gate flags, as in the triad and @check-clr-aot@).
module Main (main) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (isInfixOf, isPrefixOf)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import ClrBenchCorpus (KernelSpec (..), kernelEntry, lookupKernel)
import ClrIlcPipeline
  ( TargetRid (..)
  , allTargetRids
  , confineIlcInputs
  , ilcResponseFile
  , ilcResponseFileChecked
  , nativeLinkerRsp
  , nativeLinkerRspChecked
  , rootDescriptorXml
  , rootDescriptorXmlB3
  , rootDescriptorXmlB3Checked
  , verifyIlcResponseFile
  )
import ClrLiveRunner
  ( BenchCellOut (..)
  , classifyRatio
  , meanNsChecked
  , ratioChecked
  , validateBenchCell
  )
import ClrTargetInfo
  ( clrAotTriple
  , clrTargetTriple
  , clrTargetTripleFor
  , clrValidateTriple
  )
import ClrTelemetryProfiler
  ( KernelTelemetry (..)
  , PassLevel (..)
  , compileKernel
  , oracleKernelValue
  , oracleKernelValueIn
  , profileKernel
  , profileKernelOnce
  , resolveEntryMethod
  , resolveEntryMethodIn
  , staticMetrics
  , staticMetricsIn
  )
import MstgAst (MstgIdent (..), MstgModule)
import MstgToCilDll (verifyBridgeDllSummary)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | One named assertion.
type Check = (String, Bool)

-- | True for @Left@ outcomes.
isLeftE :: Either String a -> Bool
isLeftE e = case e of
  Left _err -> True
  Right _val -> False

-- | True for @Right@ outcomes.
isRightE :: Either String a -> Bool
isRightE e = case e of
  Left _err -> False
  Right _val -> True

-- | Report one leg: every failure prints immediately, then the leg
-- verdict line with exact counts. Returns @(asserts, failures)@.
runLeg :: String -> [Check] -> IO (Int, Int)
runLeg name checks = do
  let bad = [n | (n, cond) <- checks, not cond]
  mapM_ (\n -> putStrLn ("FAIL " ++ name ++ ":" ++ n)) bad
  putStrLn ("Pass: " ++ name ++ " -- asserts=" ++ show (length checks)
    ++ " failed=" ++ show (length bad))
  return (length checks, length bad)

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

testApp :: String
testApp = "b3-app"

testEntries :: [String]
testEntries = ["B3.Kernels.rfib", "B3.Kernels.Main"]

testFfis :: [String]
testFfis = ["c_b3", "c_puts"]

testHot :: [String]
testHot = ["Closure", "Thunk"]

testCold :: [String]
testCold = ["ConR2", "Pap"]

-- | A valid dashboard cell: 1000ns native, 2000ns target, ratio 2.0.
goodCell :: BenchCellOut
goodCell =
  BenchCellOut "bench" "variant" True 5 1000.0 2000.0 2.0 "regression" "pass" []

-- | A valid cell at an arbitrary ratio with matching classification.
mkCell :: Double -> String -> BenchCellOut
mkCell ratio cls =
  BenchCellOut "bench" "variant" True 5 1000.0 (1000.0 * ratio) ratio cls "pass" []

-- ---------------------------------------------------------------------------
-- Leg 1: target triple selection and gate (regression + positive + negative)
-- ---------------------------------------------------------------------------

targetChecks :: [Check]
targetChecks =
  [ ("triple:selector-aot", clrTargetTripleFor True == clrAotTriple)
  , ("triple:selector-jit", clrTargetTripleFor False == clrTargetTriple)
  , ("triple:gate-aot", clrValidateTriple clrAotTriple == Right True)
  , ("triple:gate-jit", clrValidateTriple clrTargetTriple == Right False)
  , ("triple:refuse-empty", isLeftE (clrValidateTriple ""))
  , ("triple:refuse-linux-host", isLeftE (clrValidateTriple "x86_64-linux"))
  , ("triple:refuse-darwin-host", isLeftE (clrValidateTriple "aarch64-darwin"))
  , ("triple:refuse-case", isLeftE (clrValidateTriple "CLR-UNKNOWN-NET10"))
  , ("triple:refuse-progname",
      isLeftE (clrValidateTriple "clr-unknown-net10-aot-ghc"))
  , ("triple:refuse-trailing-space",
      isLeftE (clrValidateTriple "clr-unknown-net10 "))
  ]

-- ---------------------------------------------------------------------------
-- Leg 2: ILC pipeline (checked emission, cold trim, determinism, refusal)
-- ---------------------------------------------------------------------------

-- | Swap the first adjacent pair of @-r:@ lines (builds an unsorted
-- candidate the verifier must refuse).
swapAdjRef :: [String] -> [String]
swapAdjRef (a : b : rest)
  | "-r:" `isPrefixOf` a && "-r:" `isPrefixOf` b = b : a : rest
swapAdjRef (a : rest) = a : swapAdjRef rest
swapAdjRef [] = []

ilcChecks :: [Check]
ilcChecks = parityChecks ++ acceptChecks ++ determinismChecks
  ++ b3Checks ++ refusalChecks
  where
    refs :: [String]
    refs = ["b.dll", "a.dll"]
    objs :: [FilePath]
    objs = ["b.o", "a.o"]
    canon :: TargetRid -> String
    canon rid = ilcResponseFile testApp rid refs
    -- Regression: the checked emitters agree with the pre-slice paths
    -- on every valid input (fails pre-fix: the symbols do not exist).
    parityChecks =
      [ ("ilc:checked-parity-" ++ show rid,
          ilcResponseFileChecked testApp rid refs
            == Right (ilcResponseFile testApp rid refs))
      | rid <- allTargetRids
      ]
      ++ [ ("ilc:link-parity-" ++ show rid,
          nativeLinkerRspChecked testApp rid objs
            == Right (nativeLinkerRsp testApp rid objs))
      | rid <- allTargetRids
      ]
    -- Positive: the verifier accepts every canonical file.
    acceptChecks =
      [ ("ilc:verify-accept-" ++ show rid,
          verifyIlcResponseFile (canon rid) testApp rid refs == Right ())
      | rid <- allTargetRids
      ]
    -- Positive: determinism under input permutation, plus confined
    -- inputs sort and deduplicate.
    determinismChecks =
      [ ("ilc:checked-deterministic",
          ilcResponseFileChecked testApp RidOsxArm64 ["b.dll", "a.dll"]
            == ilcResponseFileChecked testApp RidOsxArm64 ["a.dll", "b.dll"])
      , ("ilc:confine-sorts",
          confineIlcInputs ["b.o", "a.o", "a.o"] == Right ["a.o", "b.o"])
      , ("ilc:b3-deterministic",
          rootDescriptorXmlB3 testApp (reverse testEntries) (reverse testFfis)
              (reverse testHot) (reverse testCold)
            == rootDescriptorXmlB3 testApp testEntries testFfis testHot testCold)
      ]
    b3 :: String
    b3 = rootDescriptorXmlB3 testApp testEntries testFfis testHot testCold
    classic :: String
    classic = rootDescriptorXml testApp testEntries testFfis (testHot ++ testCold)
    -- Regression + positive: the B3 descriptor keeps every hot line of
    -- the classic descriptor byte-identical, demotes cold closures to
    -- code-only roots, and stays total (hot wins on overlap).
    b3Checks =
      [ ("ilc:b3-app", testApp `isInfixOf` b3)
      , ("ilc:b3-cold-note", "cold-trimmed" `isInfixOf` b3)
      , ("ilc:b3-hot-entry",
          "Type Name=\"B3.Kernels.rfib\" Preserve=\"all\"" `isInfixOf` b3)
      , ("ilc:b3-hot-entry-classic",
          "Type Name=\"B3.Kernels.rfib\" Preserve=\"all\"" `isInfixOf` classic)
      , ("ilc:b3-hot-ffi",
          "Method Name=\"c_b3\" Preserve=\"all\"" `isInfixOf` b3)
      , ("ilc:b3-hot-closure",
          "Type Name=\"GhcClr.Rts.Thunk\" Preserve=\"all\"" `isInfixOf` b3)
      , ("ilc:b3-cold-bare",
          "Type Name=\"GhcClr.Rts.Pap\" />" `isInfixOf` b3)
      , ("ilc:b3-cold-no-preserve",
          not ("GhcClr.Rts.Pap\" Preserve" `isInfixOf` b3))
      , ("ilc:b3-checked-good",
          rootDescriptorXmlB3Checked testApp testEntries testFfis testHot testCold
            == Right b3)
      , ("ilc:b3-overlap-hot-wins",
          let overlapped =
                rootDescriptorXmlB3 testApp testEntries testFfis testHot
                  (testCold ++ testHot)
          in "Type Name=\"GhcClr.Rts.Thunk\" Preserve=\"all\""
              `isInfixOf` overlapped
            && not ("GhcClr.Rts.Thunk\" />" `isInfixOf` overlapped))
      ]
    -- Negative: every out-of-contract input fails closed, and every
    -- tampered candidate file is refused with a diagnostic.
    refusalChecks =
      [ ("ilc:refuse-empty-app",
          isLeftE (ilcResponseFileChecked "" RidOsxArm64 refs))
      , ("ilc:refuse-link-empty-app",
          isLeftE (nativeLinkerRspChecked "" RidOsxArm64 objs))
      , ("ilc:refuse-abs-ref",
          isLeftE (ilcResponseFileChecked testApp RidOsxArm64 ["/abs/a.dll"]))
      , ("ilc:refuse-dots-ref",
          isLeftE (ilcResponseFileChecked testApp RidOsxArm64 ["a/../b.dll"]))
      , ("ilc:refuse-remote-ref",
          isLeftE (ilcResponseFileChecked testApp RidOsxArm64 ["https://x/a.dll"]))
      , ("ilc:refuse-b3-empty-app",
          isLeftE
            (rootDescriptorXmlB3Checked "" testEntries testFfis testHot testCold))
      , ("ilc:refuse-b3-overlap",
          isLeftE
            (rootDescriptorXmlB3Checked testApp testEntries testFfis testHot
              (testCold ++ testHot)))
      , ("ilc:refuse-truncated",
          isLeftE
            (verifyIlcResponseFile (take 20 (canon RidOsxArm64)) testApp
              RidOsxArm64 refs))
      , ("ilc:refuse-rid-swap",
          isLeftE
            (verifyIlcResponseFile (canon RidOsxArm64) testApp RidLinuxX64 refs))
      , ("ilc:refuse-subset-refs",
          isLeftE
            (verifyIlcResponseFile (ilcResponseFile testApp RidOsxArm64 ["b.dll"])
              testApp RidOsxArm64 refs))
      , ("ilc:refuse-dup-ref",
          isLeftE
            (verifyIlcResponseFile (canon RidOsxArm64 ++ "-r:a.dll\n") testApp
              RidOsxArm64 refs))
      , ("ilc:refuse-unsorted-refs",
          isLeftE
            (verifyIlcResponseFile
              (unlines (swapAdjRef (lines (canon RidOsxArm64)))) testApp
              RidOsxArm64 refs))
      ]

-- ---------------------------------------------------------------------------
-- Leg 3: single-verify telemetry over the real @tak@ corpus kernel
-- ---------------------------------------------------------------------------

-- | The @tak@ corpus entry module and identity (real-corpus positive
-- leg: @ksExpected == 7@).
takParts :: Maybe (MstgModule, MstgIdent, Integer)
takParts = case lookupKernel "tak" of
  Nothing -> Nothing
  Just ks -> Just (kernelEntry ks, ksEntry ks, ksExpected ks)

-- | The verified @tak@ image bytes at @-O0@ (one compile per leg run).
takDll :: Either String ByteString
takDll = case takParts of
  Nothing -> Left "MbClrAotOptB3Check: tak kernel missing from corpus"
  Just (entryMod, _entry, _want) -> case compileKernel entryMod Opt0 of
    Left why -> Left why
    Right pair -> Right (snd pair)

telemetryChecks :: [Check]
telemetryChecks = case takParts of
  Nothing -> [("telemetry:tak-present", False)]
  Just (entryMod, entry, want) ->
    regressionChecks ++ positiveChecks ++ negativeChecks
    where
      prof0 = profileKernel entryMod entry Opt0
      once0 = profileKernelOnce entryMod entry Opt0
      prof6 = profileKernel entryMod entry Opt6
      once6 = profileKernelOnce entryMod entry Opt6
      -- Regression: the B3 path is value-identical to the pre-slice
      -- path at both pass levels (fails pre-fix: no 'profileKernelOnce').
      regressionChecks =
        [ ("telemetry:once-eq-opt0", once0 == prof0)
        , ("telemetry:once-eq-opt6", once6 == prof6)
        , ("telemetry:once-right-opt0", isRightE once0)
        , ("telemetry:once-right-opt6", isRightE once6)
        ]
      -- Positive: real-corpus values plus summary-sharing parity on
      -- the verified image.
      positiveChecks =
        [ ("telemetry:tak-value-opt0",
            fmap (fst . ktEval) prof0 == Right want)
        , ("telemetry:tak-value-opt6",
            fmap (fst . ktEval) prof6 == Right want)
        , ("telemetry:tak-oracle-opt0",
            fmap ktOracle prof0 == Right want)
        , ("telemetry:static-parity", staticParity)
        , ("telemetry:resolve-parity", resolveParity)
        , ("telemetry:oracle-parity", oracleParity)
        ]
      -- Negative: corrupt and out-of-contract images fail closed on
      -- both paths with matching verdicts.
      negativeChecks =
        [ ("telemetry:static-refuse-corrupt",
            isLeftE (staticMetrics corrupt))
        , ("telemetry:resolve-refuse-corrupt",
            isLeftE (resolveEntryMethod corrupt "runTak"))
        , ("telemetry:refuse-parity-corrupt",
            isLeftE (staticMetrics corrupt)
              == isLeftE (resolveEntryMethod corrupt "runTak"))
        , ("telemetry:static-refuse-empty", isLeftE (staticMetrics BS.empty))
        , ("telemetry:resolve-refuse-unknown",
            case summaryCase of
              Left _why -> False
              Right summary ->
                isLeftE (resolveEntryMethodIn summary "no-such-entry"))
        , ("telemetry:oracle-refuse-unknown",
            case summaryCase of
              Left _why -> False
              Right summary -> case dllCase of
                Left _why2 -> False
                Right dll ->
                  isLeftE (oracleKernelValueIn summary dll "no-such-entry"))
        , ("telemetry:oracle-refuse-corrupt",
            isLeftE (oracleKernelValue corrupt "runTak"))
        ]
      dllCase = takDll
      corrupt = case dllCase of
        Left _why -> BS.empty
        Right dll -> BS.take 64 dll
      summaryCase = case dllCase of
        Left why -> Left why
        Right dll -> verifyBridgeDllSummary dll
      staticParity = case (summaryCase, dllCase) of
        (Right summary, Right dll) ->
          staticMetrics dll == Right (staticMetricsIn summary dll)
        _other -> False
      resolveParity = case (summaryCase, dllCase) of
        (Right summary, Right dll) ->
          resolveEntryMethod dll (miName entry)
            == resolveEntryMethodIn summary (miName entry)
        _other -> False
      oracleParity = case (summaryCase, dllCase) of
        (Right summary, Right dll) ->
          oracleKernelValue dll (miName entry)
            == oracleKernelValueIn summary dll (miName entry)
        _other -> False

-- ---------------------------------------------------------------------------
-- Leg 4: fail-closed runner statistics and cell gates
-- ---------------------------------------------------------------------------

runnerChecks :: [Check]
runnerChecks = regressionChecks ++ positiveChecks ++ negativeChecks
  where
    -- Regression: the checked statistics agree with the pre-slice
    -- paths on valid inputs (fails pre-fix: the symbols do not exist).
    regressionChecks =
      [ ("runner:mean-checked", meanNsChecked [2.0, 4.0] == Right 3.0)
      , ("runner:ratio-checked", ratioChecked 2.0 6.0 == Right 3.0)
      , ("runner:cell-accept", validateBenchCell goodCell == Right goodCell)
      ]
    -- Positive: every classification boundary validates with an exact
    -- stored ratio and matching verdict.
    positiveChecks =
      [ ("runner:cell-improvement",
          validateBenchCell (mkCell 0.5 "improvement") == Right (mkCell 0.5 "improvement"))
      , ("runner:cell-low-edge",
          validateBenchCell (mkCell 0.9 "inconclusive") == Right (mkCell 0.9 "inconclusive"))
      , ("runner:cell-mid",
          validateBenchCell (mkCell 1.0 "inconclusive") == Right (mkCell 1.0 "inconclusive"))
      , ("runner:cell-high-edge",
          validateBenchCell (mkCell 1.1 "inconclusive") == Right (mkCell 1.1 "inconclusive"))
      , ("runner:cell-regression",
          validateBenchCell (mkCell 2.0 "regression") == Right (mkCell 2.0 "regression"))
      , ("runner:classify-anchors",
          classifyRatio 0.5 == "improvement"
            && classifyRatio 1.0 == "inconclusive"
            && classifyRatio 2.0 == "regression")
      ]
    -- Negative: empty, non-finite, and non-physical samples fail
    -- closed, as do malformed cells.
    negativeChecks =
      [ ("runner:mean-refuse-empty", isLeftE (meanNsChecked []))
      , ("runner:mean-refuse-nan", isLeftE (meanNsChecked [0 / 0]))
      , ("runner:mean-refuse-inf", isLeftE (meanNsChecked [1 / 0]))
      , ("runner:mean-refuse-negative", isLeftE (meanNsChecked [-1.0]))
      , ("runner:mean-refuse-mixed", isLeftE (meanNsChecked [1.0, -2.0]))
      , ("runner:ratio-refuse-nan", isLeftE (ratioChecked (0 / 0) 1.0))
      , ("runner:ratio-refuse-inf", isLeftE (ratioChecked (1 / 0) 2.0))
      , ("runner:ratio-refuse-zero-native", isLeftE (ratioChecked 0.0 1.0))
      , ("runner:ratio-refuse-negative-native", isLeftE (ratioChecked (-1.0) 1.0))
      , ("runner:ratio-refuse-negative-target", isLeftE (ratioChecked 1.0 (-1.0)))
      , ("runner:cell-refuse-zero-blocks",
          isLeftE (validateBenchCell
            (BenchCellOut "bench" "variant" True 0 1000.0 2000.0 2.0
              "regression" "pass" [])))
      , ("runner:cell-refuse-negative-blocks",
          isLeftE (validateBenchCell
            (BenchCellOut "bench" "variant" True (-1) 1000.0 2000.0 2.0
              "regression" "pass" [])))
      , ("runner:cell-refuse-empty-oracle",
          isLeftE (validateBenchCell
            (BenchCellOut "bench" "variant" True 5 1000.0 2000.0 2.0
              "regression" "" [])))
      , ("runner:cell-refuse-ratio-mismatch",
          isLeftE (validateBenchCell
            (BenchCellOut "bench" "variant" True 5 1000.0 2000.0 3.0
              "regression" "pass" [])))
      , ("runner:cell-refuse-class-mismatch",
          isLeftE (validateBenchCell
            (BenchCellOut "bench" "variant" True 5 1000.0 2000.0 2.0
              "improvement" "pass" [])))
      ]

-- ---------------------------------------------------------------------------
-- Driver
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  (a1, f1) <- runLeg "b3-target-info" targetChecks
  (a2, f2) <- runLeg "b3-ilc" ilcChecks
  (a3, f3) <- runLeg "b3-telemetry" telemetryChecks
  (a4, f4) <- runLeg "b3-runner" runnerChecks
  let total = a1 + a2 + a3 + a4
      failed = f1 + f2 + f3 + f4
  putStrLn ("MB-CLR-AOT-OPT-B3: " ++ show total ++ " assertions, "
    ++ show failed ++ " failures")
  if total >= 60 && failed == 0
    then exitSuccess
    else do
      putStrLn ("MB-CLR-AOT-OPT-B3: need >= 60 assertions, all passing (got "
        ++ show total ++ " with " ++ show failed ++ " failures)")
      exitFailure
