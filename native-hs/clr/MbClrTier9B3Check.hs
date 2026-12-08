-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification for the @mb-clr-tier9-b3@ slice:
-- B9 lowering\/runner\/emission linearization for the unified CLR
-- backend: first-hit leaf search, cons-chain notes, 'ShowS'
-- difference-list JSON, single-pass means and oracle comparison,
-- adjacent-dedup canonicalization, single-pass target probes and
-- daemon parsing, and allocation-free oracle name matching.
--
-- The slice adds general-purpose, benchmark-agnostic optimizations
-- (INV-QUAL-006: no benchmark-name special-casing):
--
-- * 'kernelPInvokeB9' \/ 'compactFirstB9' \/ 'bundleNotesB9':
--   first-hit leaf search, newline-prefix notes, and cons-chain
--   bundle notes behind the exact legacy bundle shapes
--   (see Note [Tier9 B3 Emitter Builders]);
-- * 'meanNsB9' \/ 'jsonEscapeB9' \/ 'renderJsonB9' \/
--   'eqUnlinesB9': single strict mean pass, difference-list JSON,
--   and allocation-free oracle comparison behind the exact legacy
--   statistics and rendering shapes
--   (see Note [Tier9 B3 Runner Linearization]);
-- * 'sortNubB9': sort plus adjacent deduplication behind the exact
--   legacy category and report-mode shapes
--   (see Note [Tier9 B3 NoFib Builders]);
-- * 'isInfixOfFoldCaseB9' \/ 'parseNatB9': single-pass
--   case-insensitive program-name search and strict digit
--   validation\/accumulation behind the exact legacy probe shapes
--   (see Note [Tier9 B3 Target Probes]);
-- * 'allDigitsB9' plus 'stripPrefix' socket matching: single-pass
--   digit and prefix parsing behind the exact legacy daemon shapes
--   (see Note [Tier9 B3 Daemon Parsing]);
-- * 'shortParentB9' \/ 'eqFoldCaseB9': difference-list parent
--   suffix and allocation-free case-insensitive equality behind the
--   exact legacy dispatch shapes
--   (see Note [Tier9 B3 Oracle Matching]).
--
-- Every leg prints @Pass@\/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: regression pins (B9 shapes present, value-identical to the
-- legacy paths and independent oracles), positive pins (valid
-- general, boundary, and real-corpus inputs), and negative pins
-- (corrupt\/out-of-contract inputs fail closed deterministically).
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \
-- >   -Wincomplete-record-updates -Widentities -Wredundant-constraints \
-- >   -Wmissing-export-lists -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers -package directory -package filepath \
-- >   -package process -package unix \
-- >   -inative-hs/clr -inative-hs/jstg \
-- >   -main-is Main native-hs/clr/MbClrTier9B3Check.hs \
-- >   -outputdir <work>/obj -o <work>/mb-clr-tier9-b3-check
module Main (main) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (isDigit, toLower)
import Data.List (isInfixOf, nub, sort)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (takeFileName)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import CilAst
  ( CilAssembly (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilPInvoke (..)
  , CilType (..)
  , CilTypeDef (..)
  , sysObject
  , version0000
  )
import CilDllWriter (writeDll)
import CilSimOracle
  ( OracleValue (..)
  , eqFoldCaseB9
  , evalMethod
  , fuelBound
  , kernelArgs
  , shortParent
  , shortParentB9
  )
import ClrCompilerDaemon
  ( DaemonCache
  , DaemonConfig (..)
  , DaemonMode (..)
  , DaemonRequest (..)
  , allDigitsB9
  , daemonCacheSize
  , insertDaemonCache
  , lookupDaemonCache
  , newDaemonCache
  , normalizeDaemonRequest
  , parseDaemonArgs
  )
import ClrLiveExeEmitter
  ( bundleNotesB9
  , compactFirstB9
  , emitRealKernel
  , kernelPInvoke
  , kernelPInvokeB9
  )
import ClrLiveKernelCommon (RealKernel (..), timingDelimiter)
import ClrLiveRunner
  ( BenchCellOut (..)
  , Json (..)
  , NofibOut (..)
  , benchCellJson
  , benchKernels
  , checkKernelOracle
  , classifyRatio
  , coldBlocks
  , eqUnlinesB9
  , itersPerRun
  , jsonEscape
  , jsonEscapeB9
  , meanNs
  , meanNsB9
  , meanNsChecked
  , nofibOkStatus
  , nofibResultJson
  , parseTimedOutput
  , ratioChecked
  , renderBenchSummary
  , renderJson
  , renderJsonB9
  , renderNofibSummary
  , validateBenchCell
  , warmBlocks
  )
import ClrNofibHarness
  ( NofibKernel (..)
  , NofibMode (..)
  , NofibResult (..)
  , expectedNofibValue
  , modeName
  , nofibKernelCategories
  , nofibKernelClass
  , nofibKernelNames
  , nofibKernels
  , nofibReportJson
  , runNofibKernel
  , sortNubB9
  )
import ClrTargetInfo
  ( clrAotTriple
  , clrCppDefines
  , clrInfoFields
  , clrIsFixedSingleCap
  , clrLeakedHostMacros
  , clrTargetTriple
  , clrTargetTripleFor
  , clrValidateTarget
  , clrValidateTriple
  , isAotProgName
  , isInfixOfFoldCaseB9
  , parseNatB9
  )
import PeCliVerifier (verifyDll)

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

-- | A static method with no locals.
plainMethod :: String -> CilType -> [CilInstr] -> CilMethod
plainMethod name ret body = CilMethod
  name ret [] True True False True [] Nothing body Nothing False

-- | One class holding the given static methods.
mkType :: String -> [CilMethod] -> CilTypeDef
mkType name methods = CilTypeDef
  name "Kernels" True False False sysObject [] methods

-- | A minimal kernel bundle fixture: the program type carries the
-- given methods, the extras ride along, and the oracle stdout is the
-- given text (the assembly is inert: refusal legs never reach it).
mkKernel :: String -> String -> [CilMethod] -> [CilTypeDef] -> RealKernel
mkKernel app out progMethods extras = RealKernel
  { rkBenchmark = "k"
  , rkVariant = "v"
  , rkApp = app
  , rkProgram = mkType "Program" progMethods
  , rkExtraTypes = extras
  , rkAssembly = CilAssembly "MbClrTier9B3" version0000 [] Nothing
  , rkNativeSource = ""
  , rkExpectedStdout = out
  }

-- | A P\/Invoke leaf method.
leafMethod :: String -> String -> String -> CilMethod
leafMethod name lib entry =
  (plainMethod name TVoid [IRet])
    { metPInvoke = Just (CilPInvoke lib entry 0)
    }

-- | Kernels exercising every leaf-search path.
noPinKernel :: RealKernel
noPinKernel = mkKernel "NoPin" "42\n"
  [plainMethod "Run" TInt32 [ILdcI4 1, IRet]] []

progPinKernel :: RealKernel
progPinKernel = mkKernel "ProgPin" "7\n"
  [ plainMethod "Setup" TVoid [IRet]
  , leafMethod "Leaf" "ffi_helper" "bench_transform"
  ] []

extraPinKernel :: RealKernel
extraPinKernel = mkKernel "ExtraPin" "7\n"
  [plainMethod "Run" TInt32 [ILdcI4 1, IRet]]
  [ mkType "Helpers" [plainMethod "Help" TVoid [IRet]]
  , mkType "Leaves" [leafMethod "Leaf" "m2" "e2"]
  ]

multiPinKernel :: RealKernel
multiPinKernel = mkKernel "MultiPin" "7\n"
  [leafMethod "First" "ffi_helper" "bench_transform"]
  [mkType "Leaves" [leafMethod "Second" "m2" "e2"]]

-- | The independent first-line oracle: the first element of @lines@
-- output, or the empty string when there is none.
oracleFirst :: String -> String
oracleFirst s = case lines s of
  (first : _) -> first
  [] -> ""

-- | The second note line, or the empty string for short lists.
secondNote :: [String] ->  String
secondNote (_ : x : _) = x
secondNote _ = ""

-- ---------------------------------------------------------------------------
-- Legs
-- ---------------------------------------------------------------------------

-- | Emitter leg: regression (B9 search, prefix, and notes agree with
-- the legacy shapes and independent oracles), positive (boundary and
-- multi-leaf inputs, exact note text), negative (empty app names fail
-- closed, notes stay total).
-- (see Note [Tier9 B3 Emitter Builders]).
legEmitter :: [Check]
legEmitter = regression ++ positive ++ negative
  where
    compactCorpus :: [String]
    compactCorpus =
      [ ""
      , "a"
      , "a\n"
      , "a\nb\nc"
      , "\n"
      , "a\r\nb"
      , "no-newline-at-all"
      , concat (replicate 500 "xy\n") ++ "end"
      ]
    regression :: [Check]
    regression =
      [ ("pin-none-agree"
        , kernelPInvoke noPinKernel == kernelPInvokeB9 noPinKernel)
      , ("pin-prog-agree"
        , kernelPInvoke progPinKernel == kernelPInvokeB9 progPinKernel)
      , ("pin-extra-agree"
        , kernelPInvoke extraPinKernel == kernelPInvokeB9 extraPinKernel)
      , ("pin-first-wins"
        , kernelPInvoke multiPinKernel == Just ("ffi_helper", "bench_transform")
          && kernelPInvokeB9 multiPinKernel
            == kernelPInvoke multiPinKernel)
      , ("compact-agree"
        , all (\s -> compactFirstB9 s == oracleFirst s) compactCorpus)
      , ("compact-crlf", compactFirstB9 "a\r\nb" == "a\r")
      , ("notes-no-pin"
        , bundleNotesB9 noPinKernel Nothing
          == [ "entry=Bench.Program.Main(string[])->void"
             , "oracle=42"
             , "output=System.Console.WriteLine(int64)"
             , "timing=System.Diagnostics.Stopwatch.GetTimestamp/get_Frequency"
             ])
      , ("notes-pin"
        , bundleNotesB9 progPinKernel (Just ("ffi_helper", "bench_transform"))
          == [ "entry=Bench.Program.Main(string[])->void"
             , "oracle=7"
             , "output=System.Console.WriteLine(int64)"
             , "timing=System.Diagnostics.Stopwatch.GetTimestamp/get_Frequency"
             , "pinvoke=DllImport(ffi_helper, bench_transform, cdecl)"
             ])
      ]
    positive :: [Check]
    positive =
      [ ("pin-prog-leaf"
        , kernelPInvoke progPinKernel == Just ("ffi_helper", "bench_transform"))
      , ("pin-extra-leaf"
        , kernelPInvoke extraPinKernel == Just ("m2", "e2"))
      , ("pin-none", kernelPInvoke noPinKernel == Nothing)
      , ("notes-second-line"
        , secondNote (bundleNotesB9 noPinKernel Nothing) == "oracle=42")
      , ("notes-multiline"
        , secondNote (bundleNotesB9 (mkKernel "M" "l1\nl2\n" [] []) Nothing)
          == "oracle=l1")
      , ("compact-long"
        , compactFirstB9 (replicate 5000 'x' ++ "\nrest")
          == replicate 5000 'x')
      ]
    negative :: [Check]
    negative =
      [ ("empty-app-refused"
        , isLeftE (emitRealKernel (mkKernel "" "1\n" [] [])))
      , ("empty-app-message"
        , case emitRealKernel (mkKernel "" "1\n" [] []) of
            Left msg -> "empty app name" `isInfixOf` msg
            Right _val -> False)
      , ("empty-app-valid-asm-refused"
        , isLeftE (emitRealKernel noPinKernel { rkApp = "" }))
      , ("notes-total"
        , not (null (bundleNotesB9 (mkKernel "M" "" [] []) Nothing)))
      ]

-- | The independent mean oracle: the legacy two-pass formula.
meanOracle :: [Double] -> Double
meanOracle xs = sum xs / fromIntegral (length xs)

-- | One representative dashboard cell.
sampleCell :: BenchCellOut
sampleCell = BenchCellOut
  { bcoBenchmark = "sample"
  , bcoVariant = "v"
  , bcoWarm = True
  , bcoBlocks = 5
  , bcoNativeNs = 2.0
  , bcoTargetNs = 2.0
  , bcoRatio = 1.0
  , bcoClassification = "inconclusive"
  , bcoOracleStatus = "ok"
  , bcoExtra = []
  }

-- | One representative NoFib result row.
sampleNofib :: NofibOut
sampleNofib = NofibOut
  { noBenchmark = "sample"
  , noCategory = "imaginary"
  , noOk = True
  , noRatio = 1.0
  , noExtra = []
  }

-- | Runner leg: regression (B9 mean, escape, rendering, and oracle
-- comparison agree with the legacy formulas and exact goldens),
-- positive (boundary, large, and real-corpus summaries), negative
-- (malformed protocols and inconsistent cells fail closed).
-- (see Note [Tier9 B3 Runner Linearization]).
legRunner :: [Check]
legRunner = regression ++ positive ++ negative
  where
    meanCorpus :: [[Double]]
    meanCorpus =
      [ [1.0]
      , [2.0, 4.0, 6.0]
      , [0.5, -0.5, 1.25, -1.25]
      , [1e9, 1.0, -1e9]
      , map fromIntegral ([1 .. 1000] :: [Int])
      ]
    jsonCorpus :: [Json]
    jsonCorpus =
      [ JNull
      , JBool True
      , JBool False
      , JInt (-42)
      , JNum 1.5
      , JStr "a\"b\nc\x01"
      , JArr [JInt 1, JStr "x", JNull]
      , JObj [("a", JInt 1), ("b", JBool True)]
      , JObj [("cells", JArr [JObj []])]
      , JArr []
      , JObj []
      ]
    unlinesCorpus :: [([String], String)]
    unlinesCorpus =
      [ ([], "")
      , ([], "x")
      , (["a"], "a\n")
      , (["a"], "a")
      , (["a", "b"], "a\nb\n")
      , (["a"], "a\n\n")
      , (["a\nb"], "a\nb\n")
      , ([""], "\n")
      , (["a\rb"], "a\rb\n")
      , ([""], "")
      , ([replicate 2000 'z'], replicate 2000 'z' ++ "\n")
      ]
    timedOk :: String
    timedOk = "7\n" ++ timingDelimiter ++ "\n100\n1\n2\n3\n4\n5\n"
    regression :: [Check]
    regression =
      [ ("esc-controls"
        , jsonEscape "\"\\\n\r\t\b\f" == "\\\"\\\\\\n\\r\\t\\b\\f")
      , ("esc-low"
        , jsonEscape "\x01\x1f\x00" == "\\u0001\\u001f\\u0000")
      , ("esc-passthrough"
        , jsonEscape "AZaz09 ~\x7f\x80" == "AZaz09 ~\x7f\x80")
      , ("esc-empty", jsonEscape "" == "")
      , ("esc-agree"
        , all (\s -> jsonEscape s == jsonEscapeB9 s "") compactStrings)
      , ("render-null", renderJson JNull == "null")
      , ("render-bool"
        , renderJson (JBool True) == "true"
          && renderJson (JBool False) == "false")
      , ("render-int", renderJson (JInt (-42)) == "-42")
      , ("render-num", renderJson (JNum 1.5) == "1.5")
      , ("render-nonfinite"
        , renderJson (JNum (0 / 0)) == "null"
          && renderJson (JNum (1 / 0)) == "null"
          && renderJson (JNum ((-1) / 0)) == "null")
      , ("render-str"
        , renderJson (JStr "a\"b\nc\x01") == "\"a\\\"b\\nc\\u0001\"")
      , ("render-arr"
        , renderJson (JArr [JInt 1, JStr "x", JNull]) == "[1,\"x\",null]")
      , ("render-arr-empty", renderJson (JArr []) == "[]")
      , ("render-obj"
        , renderJson (JObj [("a", JInt 1), ("b", JBool True)])
          == "{\"a\":1,\"b\":true}")
      , ("render-nested"
        , renderJson (JObj [("cells", JArr [JObj []])])
          == "{\"cells\":[{}]}")
      , ("render-agree"
        , all (\j -> renderJson j == renderJsonB9 j "") jsonCorpus)
      , ("mean-agree"
        , all (\xs -> meanNsB9 xs == meanOracle xs) meanCorpus)
      , ("mean-delegation"
        , all (\xs -> meanNs xs == meanNsB9 xs) meanCorpus)
      , ("equnlines-agree"
        , all (\(ls, s) -> eqUnlinesB9 ls s == (unlines ls == s))
          unlinesCorpus)
      ]
      where
        compactStrings :: [String]
        compactStrings =
          [ ""
          , "abc"
          , "\"\\\n\r\t\b\f\x01\x7f"
          , concat (replicate 200 "xy\"\n")
          ]
    positive :: [Check]
    positive =
      [ ("mean-golden", meanNsB9 [2.0, 4.0, 6.0] == 4.0)
      , ("mean-empty-nan", isNaN (meanNsB9 []) && isNaN (meanOracle []))
      , ("mean-large"
        , meanNsB9 (map fromIntegral ([1 .. 10000] :: [Int])) == 5000.5)
      , ("mean-negative", meanNsB9 [-1.0, -2.0, -3.0] == -2.0)
      , ("summary-has-cells"
        , "\"cells\""
          `isInfixOf` renderBenchSummary "h" "10.0.100" "t" [sampleCell])
      , ("cell-has-runtime"
        , "\"clr_net10\"" `isInfixOf` renderJson (benchCellJson sampleCell))
      , ("nofib-has-status"
        , nofibOkStatus `isInfixOf`
          renderNofibSummary "h" "10.0.100" "t" [sampleNofib])
      , ("parse-ok"
        , parseTimedOutput timedOk == Right (["7"], 100, [1, 2, 3, 4, 5]))
      , ("oracle-ok"
        , checkKernelOracle (mkKernel "K" "42\n" [] []) ["42"] == Right ())
      , ("kernel-count", length benchKernels == 39)
      , ("block-counts"
        , itersPerRun == 5 && warmBlocks == 5 && coldBlocks == 5)
      , ("classify-boundaries"
        , classifyRatio 0.9 == "inconclusive"
          && classifyRatio 1.1 == "inconclusive"
          && classifyRatio 0.89 == "improvement"
          && classifyRatio 1.11 == "regression")
      , ("nofib-row"
        , "\"sample\"" `isInfixOf` renderJson (nofibResultJson sampleNofib))
      ]
    negative :: [Check]
    negative =
      [ ("parse-no-delim", isLeftE (parseTimedOutput "7\n100\n"))
      , ("parse-bad-acc"
        , isLeftE (parseTimedOutput ("7\n" ++ timingDelimiter ++ "\nxx\n1\n")))
      , ("parse-no-timings"
        , isLeftE (parseTimedOutput ("7\n" ++ timingDelimiter ++ "\n100\n")))
      , ("oracle-mismatch"
        , isLeftE (checkKernelOracle (mkKernel "K" "42\n" [] []) ["43"]))
      , ("mean-empty", isLeftE (meanNsChecked []))
      , ("mean-nan", isLeftE (meanNsChecked [0 / 0]))
      , ("mean-infinite", isLeftE (meanNsChecked [1 / 0]))
      , ("ratio-zero-native", isLeftE (ratioChecked 0 1))
      , ("ratio-negative-target", isLeftE (ratioChecked 1 (-1)))
      , ("cell-bad-blocks"
        , isLeftE (validateBenchCell sampleCell { bcoBlocks = 0 }))
      , ("cell-bad-ratio"
        , isLeftE (validateBenchCell sampleCell { bcoRatio = 2.0 }))
      ]

-- | A kernel that can never run: no types, no methods, no reference.
bogusKernel :: NofibKernel
bogusKernel = NofibKernel
  { nkName = "bogus"
  , nkArgs = []
  , nkRef = VInt 0
  , nkAsm = CilAssembly "Bogus" version0000 [] Nothing
  , nkCategory = "cat"
  , nkStdout = ""
  , nkNativeSrc = ""
  }

-- | Find a corpus kernel by name.
findNofib :: String -> Maybe NofibKernel
findNofib name = case [k | k <- nofibKernels, nkName k == name] of
  [k] -> Just k
  _other -> Nothing

-- | NoFib leg: regression (B9 canonicalization agrees with the
-- legacy @sort . nub@ oracle on the real category list and a
-- dedup corpus; the corpus census agrees with the reference
-- oracles; one real kernel runs in both modes), positive (boundary
-- and real-corpus census), negative (unrunnable kernels and unknown
-- names fail closed).
-- (see Note [Tier9 B3 NoFib Builders]).
legNofib :: [Check]
legNofib = regression ++ positive ++ negative
  where
    nubCorpus :: [[String]]
    nubCorpus =
      [ []
      , ["a"]
      , ["b", "a", "b", "a"]
      , ["x", "x", "x"]
      , ["multicap", "aot-singlecap-N1", "multicap"]
      , map show [1 .. 200 :: Int]
      ]
    regression :: [Check]
    regression =
      [ ("cat-oracle"
        , nofibKernelCategories
          == sort (nub (map nkCategory nofibKernels)))
      , ("cat-b9"
        , nofibKernelCategories
          == sortNubB9 (map nkCategory nofibKernels))
      , ("dedup-agrees"
        , all (\xs -> sortNubB9 xs == sort (nub xs)) nubCorpus)
      , ("expected-agrees"
        , all (\k -> expectedNofibValue (nkName k) == Just (nkRef k))
          nofibKernels)
      , ("names-count"
        , length nofibKernelNames == length nofibKernels)
      , ("exp38-multicap"
        , case findNofib "exp3_8" of
            Just k -> case runNofibKernel NofibMultiCap k of
              Right r -> nrPass r && nrName r == "exp3_8"
              Left _msg -> False
            Nothing -> False)
      , ("exp38-aot"
        , case findNofib "exp3_8" of
            Just k -> case runNofibKernel NofibAotSingleCap k of
              Right r -> nrPass r && nrName r == "exp3_8"
              Left _msg -> False
            Nothing -> False)
      ]
    positive :: [Check]
    positive =
      [ ("kernel-count", length nofibKernels == 32)
      , ("names-count-32", length nofibKernelNames == 32)
      , ("cat-exact"
        , nofibKernelCategories
          == ["imaginary", "real", "shootout", "spectral"])
      , ("cat-nonempty", all (not . null) nofibKernelCategories)
      , ("stdout-nonempty", all (not . null . nkStdout) nofibKernels)
      , ("nativesrc-nonempty", all (not . null . nkNativeSrc) nofibKernels)
      , ("modes-distinct"
        , modeName NofibMultiCap == "multicap"
          && modeName NofibAotSingleCap == "aot-singlecap-N1")
      , ("report-tool"
        , "\"clr-nofib-harness\"" `isInfixOf` nofibReportJson [])
      ]
    negative :: [Check]
    negative =
      [ ("bogus-multicap"
        , isLeftE (runNofibKernel NofibMultiCap bogusKernel))
      , ("bogus-aot"
        , isLeftE (runNofibKernel NofibAotSingleCap bogusKernel))
      , ("unknown-expected"
        , expectedNofibValue "no-such-kernel" == Nothing)
      , ("empty-expected", expectedNofibValue "" == Nothing)
      , ("bogus-class", isLeftE (nofibKernelClass bogusKernel))
      ]

-- | The legacy program-name probe oracle.
oracleAot :: FilePath -> Bool
oracleAot path =
  "clr-unknown-net10-aot-ghc" `isInfixOf` map toLower (takeFileName path)

-- | The legacy digit-string oracle: empty is distinct from invalid.
oracleNat :: String -> Maybe Int
oracleNat s
  | null s = Nothing
  | all isDigit s = Just (parseNatDigits 0 s)
  | otherwise = Nothing
  where
    -- | Total strict decimal accumulation: explicit tail recursion
    -- with an evaluated accumulator, never lazy 'foldl'
    -- (INV-QUAL-004). The 'all isDigit' guard above restricts inputs
    -- to @0-9@, so the recurrence matches the old fold exactly,
    -- including two's-complement wrap on overlong digit runs.
    parseNatDigits :: Int -> String -> Int
    parseNatDigits acc [] = acc
    parseNatDigits acc (c : rest) =
      let acc' = acc * 10 + fromEnum c - fromEnum '0'
      in acc' `seq` parseNatDigits acc' rest

-- | Target leg: regression (B9 probes agree with the legacy probes
-- on program-name, fold-case, and digit corpora), positive (exact
-- triples, defines, and capability gates), negative (empty,
-- non-numeric, under-version, and hostile triples fail closed).
-- (see Note [Tier9 B3 Target Probes]).
legTarget :: [Check]
legTarget = regression ++ positive ++ negative
  where
    progCorpus :: [FilePath]
    progCorpus =
      [ ""
      , "ghc"
      , "clr-unknown-net10-ghc"
      , "clr-unknown-net10-aot-ghc"
      , "CLR-UNKNOWN-NET10-AOT-GHC"
      , "Clr-Unknown-Net10-Aot-Ghc"
      , "/nix/store/x-clr-unknown-net10-aot-ghc/bin/clr-unknown-net10-aot-ghc"
      , "/opt/clr-unknown-net10-ghc-9.14/bin/ghc"
      , "clr-unknown-net10-aot-ghc.exe"
      , "xclr-unknown-net10-aot-ghc"
      , "clr-unknown-net10-aot-gh"
      ]
    foldCorpus :: [(String, String)]
    foldCorpus =
      [ ("", "")
      , ("", "a")
      , ("a", "")
      , ("abc", "ABC")
      , ("AbC-010_x", "aBc-010_X")
      , ("abc", "abd")
      , ("abc", "ab")
      , ("ab", "abc")
      , ("clr-unknown-net10-aot-ghc", "CLR-UNKNOWN-NET10-AOT-GHC")
      , ("AEIOU", "aeiou")
      ]
    natCorpus :: [String]
    natCorpus =
      [ ""
      , "0"
      , "00"
      , "9"
      , "10"
      , "010"
      , "25"
      , "10x"
      , "x10"
      , " 10"
      , "10 "
      , "-10"
      , "99999999999999999999"
      , concat (replicate 100 "1234567890")
      ]
    regression :: [Check]
    regression =
      [ ("aot-agree", all (\p -> isAotProgName p == oracleAot p) progCorpus)
      , ("fold-agree"
        , all (\(n, h) -> isInfixOfFoldCaseB9 n h
            == (map toLower n `isInfixOf` map toLower h)) foldCorpus)
      , ("nat-agree", all (\s -> parseNatB9 s == oracleNat s) natCorpus)
      ]
    positive :: [Check]
    positive =
      [ ("target-10", clrValidateTarget "10" == Right 10)
      , ("target-25", clrValidateTarget "25" == Right 25)
      , ("target-leading-zero", clrValidateTarget "010" == Right 10)
      , ("triple-jit", clrValidateTriple clrTargetTriple == Right False)
      , ("triple-aot", clrValidateTriple clrAotTriple == Right True)
      , ("triple-for"
        , clrTargetTripleFor True == clrAotTriple
          && clrTargetTripleFor False == clrTargetTriple)
      , ("aot-prog-exact"
        , isAotProgName "clr-unknown-net10-aot-ghc"
          && isAotProgName "/x/CLR-UNKNOWN-NET10-AOT-GHC")
      , ("jit-prog", not (isAotProgName "clr-unknown-net10-ghc"))
      , ("cpp-defines"
        , clrCppDefines True
          == [ "-Dclr_HOST_ARCH=1"
             , "-Dnet10_HOST_OS=1"
             , "-Dclr_aot_HOST_ABI=1"
             ]
          && clrCppDefines False
            == ["-Dclr_HOST_ARCH=1", "-Dnet10_HOST_OS=1"])
      , ("info-fields", length (clrInfoFields True) == 5)
      , ("singlecap"
        , clrIsFixedSingleCap True ["-N1"]
          && not (clrIsFixedSingleCap False ["-N1"])
          && not (clrIsFixedSingleCap True []))
      , ("leaked"
        , clrLeakedHostMacros ["x86_64_HOST_ARCH", "-Dfoo"]
          == ["x86_64_HOST_ARCH"]
          && clrLeakedHostMacros [] == [])
      ]
    negative :: [Check]
    negative =
      [ ("target-empty"
        , clrValidateTarget ""
          == Left "-fclr-target wants a version number (want 10)")
      , ("target-alpha"
        , clrValidateTarget "1x"
          == Left "-fclr-target wants a numeric version, got: 1x")
      , ("target-low"
        , clrValidateTarget "9"
          == Left
            "-fclr-target=9 refused: need >= 10 (.NET 10 baseline)")
      , ("target-host", isLeftE (clrValidateTriple "x86_64-linux"))
      , ("target-host-empty", isLeftE (clrValidateTriple ""))
      , ("target-near-miss"
        , isLeftE (clrValidateTriple "clr-unknown-net10-ao"))
      ]

-- | The legacy digit-check oracle.
oracleDigits :: String -> Bool
oracleDigits s = not (null s) && all isDigit s

-- | Daemon leg: regression (argument parsing matches the exact
-- legacy configurations, the digit check agrees with the legacy
-- oracle, routing strips exactly the daemon flags), positive
-- (boundary configs and cache discipline), negative (missing
-- values and unknown flags stay passthrough).
-- (see Note [Tier9 B3 Daemon Parsing]).
legDaemon :: [Check]
legDaemon = regression ++ positive ++ negative
  where
    digitCorpus :: [String]
    digitCorpus =
      [ ""
      , "0"
      , "007"
      , "600"
      , "12a"
      , " 1"
      , "1 "
      , "-1"
      , "1.5"
      , concat (replicate 50 "1234567890")
      ]
    regression :: [Check]
    regression =
      [ ("parse-empty"
        , parseDaemonArgs []
          == DaemonConfig ModeDirect Nothing Nothing [])
      , ("parse-daemon"
        , parseDaemonArgs ["--daemon"]
          == DaemonConfig ModeServe Nothing Nothing [])
      , ("parse-full"
        , parseDaemonArgs
            ["--daemon", "--socket", "/tmp/s", "--daemon-idle-secs", "30", "x.hs"]
          == DaemonConfig ModeServe (Just "/tmp/s") (Just 30) ["x.hs"])
      , ("parse-socket-eq"
        , parseDaemonArgs ["--socket=/tmp/x", "--stop-daemon"]
          == DaemonConfig ModeStop (Just "/tmp/x") Nothing [])
      , ("parse-idle-nondigit"
        , dcIdleSecs (parseDaemonArgs ["--daemon-idle-secs", "abc"])
          == Nothing)
      , ("parse-order"
        , dcRemainingArgs (parseDaemonArgs ["a", "--daemon", "b"])
          == ["a", "b"])
      , ("parse-status"
        , parseDaemonArgs ["--daemon-status"]
          == DaemonConfig ModeStatus Nothing Nothing [])
      , ("digits-agree"
        , all (\s -> allDigitsB9 s == oracleDigits s) digitCorpus)
      , ("normalize-routes"
        , normalizeDaemonRequest "/c"
            ["--daemon", "x", "--stop-daemon", "--daemon-status", "y"]
            [("K", "V")]
          == DaemonRequest "/c" ["x", "y"] [("K", "V")])
      ]
    positive :: [Check]
    positive =
      [ ("cache-empty", daemonCacheSize emptyCache == 0)
      , ("cache-missing", lookupDaemonCache "a" emptyCache == Nothing)
      , ("cache-roundtrip"
        , lookupDaemonCache "a" (insertDaemonCache "a" "x" emptyCache)
          == Just "x")
      , ("cache-overwrite"
        , lookupDaemonCache "a"
            (insertDaemonCache "a" "two"
              (insertDaemonCache "a" "one" emptyCache))
          == Just "two")
      ]
      where
        emptyCache :: DaemonCache
        emptyCache = newDaemonCache
    negative :: [Check]
    negative =
      [ ("socket-empty-value"
        , dcSocketPath (parseDaemonArgs ["--socket="]) == Just "")
      , ("idle-missing-value"
        , parseDaemonArgs ["--daemon-idle-secs"]
          == DaemonConfig ModeDirect Nothing Nothing ["--daemon-idle-secs"])
      , ("unknown-passthrough"
        , parseDaemonArgs ["--frobnicate"]
          == DaemonConfig ModeDirect Nothing Nothing ["--frobnicate"])
      , ("normalize-empty"
        , normalizeDaemonRequest "/c" [] []
          == DaemonRequest "/c" [] [])
      ]

-- | A tiny verifiable assembly: two constant kernels.
simAsm :: CilAssembly
simAsm = CilAssembly "MbClrTier9B3" version0000 [td] Nothing
  where
    td :: CilTypeDef
    td = mkType "Kernels"
      [ plainMethod "Const" TInt32 [ILdcI4 41, IRet]
      , plainMethod "Seven" TInt32 [ILdcI4 7, IDup, IPop, IRet]
      ]

-- | The legacy fold-case oracle.
oracleFoldEq :: String -> String -> Bool
oracleFoldEq a b = map toLower a == map toLower b

-- | Sim leg: regression (B9 parent suffix and fold-case equality
-- agree with the legacy formulas; the fixture DLL verifies and
-- simulates identically), positive (boundary names and
-- case-insensitive dispatch), negative (unknown kernels and
-- corrupt images fail closed).
-- (see Note [Tier9 B3 Oracle Matching]).
legSim :: ByteString -> [Check]
legSim dll = regression ++ positive ++ negative
  where
    parentCorpus :: [String]
    parentCorpus =
      [ ""
      , "a"
      , "A.B"
      , "a.b.c"
      , ".a"
      , "a."
      , "a..b"
      , ".."
      , "System.Object"
      , "GhcClr.Rts.Closure"
      , "nodotsatall"
      , concat (replicate 200 "ab.") ++ "end"
      ]
    foldCorpus :: [(String, String)]
    foldCorpus =
      [ ("", "")
      , ("", "a")
      , ("a", "")
      , ("A", "a")
      , ("Hello", "hELLo")
      , ("abc", "abd")
      , ("abc", "ab")
      , ("ab", "abc")
      , ("WriteLine", "writeline")
      , ("AEIOUaeiou", "aeiouAEIOU")
      ]
    regression :: [Check]
    regression =
      [ ("parent-agree"
        , all (\s -> shortParent s == shortParentB9 s) parentCorpus)
      , ("parent-golden", shortParentB9 "System.Object" == "Object")
      , ("fold-agree"
        , all (\(a, b) -> eqFoldCaseB9 a b == oracleFoldEq a b) foldCorpus)
      , ("sim-const", evalMethod dll "Const" [] == Right (VInt 41))
      , ("sim-seven", evalMethod dll "Seven" [] == Right (VInt 7))
      , ("sim-verifies", isRightE (verifyDll dll))
      ]
    positive :: [Check]
    positive =
      [ ("args-fib20", kernelArgs "fib20" == [20])
      , ("args-deep", kernelArgs "deepRec50000" == [50000])
      , ("args-hello", kernelArgs "hello" == [])
      , ("args-unknown", kernelArgs "nope" == [])
      , ("parent-boundary"
        , shortParentB9 "" == ""
          && shortParentB9 "a" == "a"
          && shortParentB9 ".a" == "a"
          && shortParentB9 "a." == "")
      , ("fold-boundary"
        , eqFoldCaseB9 "" ""
          && not (eqFoldCaseB9 "" "a")
          && not (eqFoldCaseB9 "a" ""))
      , ("dispatch-insensitive"
        , evalMethod dll "const" [] == Right (VInt 41))
      , ("fuel-positive", fuelBound > 0)
      ]
    negative :: [Check]
    negative =
      [ ("sim-unknown", isLeftE (evalMethod dll "NoSuch" []))
      , ("sim-garbage", isLeftE (evalMethod BS.empty "Const" []))
      , ("sim-truncated"
        , isLeftE (evalMethod (BS.take 64 dll) "Const" []))
      , ("sim-hello-absent", isLeftE (evalMethod dll "hello" []))
      ]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

-- | Expected total assertion count (kept exact: the triad asserts it).
expectedAsserts :: Int
expectedAsserts = 18 + 43 + 20 + 21 + 17 + 18

-- | Run the six triad legs and check the exact tally.
runTally :: IO ()
runTally = do
  (a1, f1) <- runLeg "mb-clr-tier9-b3-emitter" legEmitter
  (a2, f2) <- runLeg "mb-clr-tier9-b3-runner" legRunner
  (a3, f3) <- runLeg "mb-clr-tier9-b3-nofib" legNofib
  (a4, f4) <- runLeg "mb-clr-tier9-b3-target" legTarget
  (a5, f5) <- runLeg "mb-clr-tier9-b3-daemon" legDaemon
  dll <- case writeDll simAsm of
    Left why -> do
      putStrLn ("FAIL mb-clr-tier9-b3-sim:emit: " ++ why)
      exitFailure
    Right out -> return out
  (a6, f6) <- runLeg "mb-clr-tier9-b3-sim" (legSim dll)
  let total = a1 + a2 + a3 + a4 + a5 + a6
      failed = f1 + f2 + f3 + f4 + f5 + f6
  putStrLn ("tally: asserts=" ++ show total ++ " failed=" ++ show failed)
  if failed /= 0 || total /= expectedAsserts
    then exitFailure
    else exitSuccess

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    [] -> runTally
    _other -> do
      putStrLn ("usage: mb-clr-tier9-b3-check: " ++ show _other)
      exitFailure
