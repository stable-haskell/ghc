-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification for the @mb-clr-tier10-b3@ slice:
-- B10 corpus\/report\/profiler\/oracle linearization for the unified
-- CLR backend: first-hit registry search, strict census,
-- difference-list NoFib reports, fused needle counting, and
-- single-pass oracle partitioning.
--
-- The slice adds general-purpose, benchmark-agnostic optimizations
-- (INV-QUAL-006: no benchmark-name special-casing):
--
-- * 'lookupKernelB10' \/ 'kernelNamesB10': first-hit search and
--   single-pass name projection behind the exact legacy registry
--   shapes (see Note [Tier10 B3 Corpus Builders]);
-- * 'lookupLiveCellB10' \/ 'liveCellIdsB10' \/ 'liveCellCountB10':
--   first-hit pair search, single-pass id projection, and a strict
--   census behind the exact legacy live-corpus shapes
--   (see Note [Tier10 B3 Live Corpus Builders]);
-- * 'nofibKernelClassB10' \/ 'findKernelB10' \/
--   'nofibReportJsonB10' \/ 'rowJsonB10': single-pass exact-unique
--   searches and difference-list dashboard rendering behind the
--   exact legacy harness shapes
--   (see Note [Tier10 B3 NoFib Linearization]);
-- * 'countSubB10' \/ 'countBothB10': single-pass prefix-walk needle
--   census and the fused dual-needle image scan behind the exact
--   legacy profiler counts (see Note [Tier10 B3 Single-Pass
--   Telemetry]);
-- * 'isTopDeclB10' \/ 'partitionTopB10' \/ 'unlinesB10' \/
--   'mkNativeSourceB10': single-pass declaration partitioning and
--   difference-list oracle rendering behind the exact legacy source
--   shape (see Note [Tier10 B3 Oracle Builders]).
--
-- The canonical MSTG->CIL lowering path ('JstgToCil',
-- 'MstgToCilDll') is untouched and stays 100% pure (INV-TEST-004).
--
-- Every leg prints @Pass@\/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: regression pins (B10 shapes present, value-identical to the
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
-- >   -main-is Main native-hs/clr/MbClrTier10B3Check.hs \
-- >   -outputdir <work>/obj -o <work>/mb-clr-tier10-b3-check
module Main (main) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Word (Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import CilAst
  ( CilAssembly (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , sysObject
  , version0000
  )
import CilSimOracle (OracleValue (..))
import ClrBenchCorpus
  ( KernelSpec (..)
  , allKernels
  , kernelNames
  , kernelNamesB10
  , lookupKernel
  , lookupKernelB10
  )
import ClrLiveBenchCorpus
  ( LiveCell (..)
  , allLiveCells
  , liveCellCount
  , liveCellCountB10
  , liveCellIds
  , liveCellIdsB10
  , lookupLiveCell
  , lookupLiveCellB10
  )
import ClrLiveKernelCommon
  ( isTopDeclB10
  , mkNativeSource
  , mkNativeSourceB10
  , partitionTopB10
  , unlinesB10
  )
import ClrNofibHarness
  ( NofibKernel (..)
  , NofibResult (..)
  , expectedNofibValue
  , findKernelB10
  , nofibKernelClass
  , nofibKernelClassB10
  , nofibKernels
  , nofibReportJson
  , nofibReportJsonB10
  , rowJsonB10
  )
import ClrTelemetryProfiler
  ( countBothB10
  , countSub
  , countSubB10
  )

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | One named assertion.
type Check = (String, Bool)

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
-- Independent oracles (reimplementations of the legacy shapes)
-- ---------------------------------------------------------------------------

-- | Legacy bench-registry shape: filter-then-first-hit.
lookupBenchOracle :: String -> [KernelSpec] -> Maybe KernelSpec
lookupBenchOracle want kernels =
  case filter ((== want) . ksName) kernels of
    (k : _) -> Just k
    [] -> Nothing

-- | Legacy live-corpus shape: comprehension-then-first-hit.
lookupLiveOracle :: String -> String -> [LiveCell] -> Maybe LiveCell
lookupLiveOracle bid variant cells =
  case filter (\c -> cellBenchmark c == bid && cellVariant c == variant) cells of
    (c : _) -> Just c
    [] -> Nothing

-- | Legacy NoFib search shape: filter-then-singleton-match.
findNofibOracle :: String -> [NofibKernel] -> Maybe NofibKernel
findNofibOracle want kernels =
  case filter ((== want) . nkName) kernels of
    [k] -> Just k
    [] -> Nothing
    (_ : _ : _) -> Nothing

-- | Legacy class-resolution shape: filter-then-singleton-match,
-- projected to the resolving class name.
classNofibOracle :: NofibKernel -> Maybe String
classNofibOracle kernel =
  case filter defines (caTypes (nkAsm kernel)) of
    [td] -> Just (tdName td)
    [] -> Nothing
    (_ : _ : _) -> Nothing
  where
    defines :: CilTypeDef -> Bool
    defines td = any ((== nkName kernel) . metName) (tdMethods td)

-- | Project an 'Either' class resolution to its class name.
rightName :: Either String CilTypeDef -> Maybe String
rightName res = case res of
  Right td -> Just (tdName td)
  Left _ -> Nothing

-- | Independent list-based non-overlapping needle census over
-- unpacked bytes (a different mechanism from the 'ByteString'
-- prefix-walk cores).
countOracle :: ByteString -> ByteString -> Int
countOracle needle hay
  | BS.null needle = 0
  | otherwise = go (BS.unpack hay) (BS.unpack needle) 0
  where
    go :: [Word8] -> [Word8] -> Int -> Int
    go [] _ acc = acc
    go xs@(_ : rest) pat acc
      | pat `isPrefixOf` xs = go (drop (length pat) xs) pat (acc + 1)
      | otherwise = go rest pat acc

-- | Legacy declaration-probe shape: prefix disjunction.
isTopDeclOracle :: String -> Bool
isTopDeclOracle s =
  any (`isPrefixOf` s) ["data ", "newtype ", "type ", "foreign "]

-- | Legacy report-row shape for kernels outside the registry
-- (category @"unknown"@), mirroring the pre-slice @(++)@ chain.
rowOracle :: NofibResult -> String
rowOracle r =
  "{\"name\":" ++ show (nrName r)
  ++ ",\"category\":\"unknown\""
  ++ ",\"mode\":" ++ show (nrMode r)
  ++ ",\"expected\":" ++ oracleOracle (nrExpected r)
  ++ ",\"actual\":" ++ oracleOracle (nrGot r)
  ++ ",\"pass\":" ++ (if nrPass r then "true" else "false")
  ++ ",\"dllBytes\":" ++ show (nrDllBytes r) ++ "}"

-- | Legacy 'OracleValue' rendering shape.
oracleOracle :: OracleValue -> String
oracleOracle (VInt k) = show k
oracleOracle (VDouble d) = show d
oracleOracle (VStr s) = show s
oracleOracle VUnit = "null"
oracleOracle VNull = "null"
oracleOracle (VRef r) = show r
oracleOracle (VBigNat n) = show n

-- | Pack an ASCII literal (mirrors the profiler's image encoder).
mkAscii :: String -> ByteString
mkAscii = BS.pack . map (fromIntegral . fromEnum)

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | A static method with no locals.
mkMethod :: String -> CilMethod
mkMethod name =
  CilMethod name TInt32 [] True True False True [] Nothing [] Nothing False

-- | One class holding the given static methods.
mkType :: String -> [String] -> CilTypeDef
mkType tname ms =
  CilTypeDef "T10" tname True False False sysObject [] (map mkMethod ms)

-- | One assembly holding the given classes.
mkAsm :: [CilTypeDef] -> CilAssembly
mkAsm tds = CilAssembly "MbClrTier10B3" version0000 tds Nothing

-- | A synthetic NoFib kernel over an explicit class list.
mkNofibKernel :: String -> [CilTypeDef] -> NofibKernel
mkNofibKernel name tds =
  NofibKernel name [] (VInt 1) (mkAsm tds) "imaginary" "1\n" ""

-- | A passing synthetic report row (unknown category by design).
synRow :: NofibResult
synRow = NofibResult "unit-a" "multicap" (VInt 3) (VInt 3) 100 True

-- | A failing synthetic report row.
synRowFail :: NofibResult
synRowFail = NofibResult "unit-b" "multicap" (VInt 4) (VInt 5) 50 False

-- | Synthetic report input.
synRows :: [NofibResult]
synRows = [synRow, synRowFail]

-- | Needle\/haystack corpus: carrier names, overlaps, empties, and a
-- thousand-byte run.
countCorpus :: [(ByteString, ByteString)]
countCorpus =
  [ (mkAscii "ValueTuple2", mkAscii "xxValueTuple2yyValueTuple2zz")
  , (mkAscii "ConTmcR2", mkAscii "ConTmcR2ConTmcR2")
  , (mkAscii "aa", mkAscii "aaaa")
  , (mkAscii "aa", mkAscii "aaa")
  , (mkAscii "aba", mkAscii "abababa")
  , (mkAscii "x", mkAscii "")
  , (mkAscii "", mkAscii "abc")
  , (mkAscii "abcdef", mkAscii "abc")
  , (mkAscii "a", mkAscii (replicate 1000 'a'))
  ]

-- | Line-list corpus: empties, values, declarations, and the
-- @"data"@-prefix boundary.
lineCorpus :: [[String]]
lineCorpus =
  [ []
  , [""]
  , ["run = 1"]
  , ["data Foo = Bar", "run = 1"]
  , ["newtype Age = Age Int", "type Pair = (Int, Int)", "x = 1"]
  , ["foreign import ccall \"f\" :: Int -> IO Int", "", "run = 1"]
  , ["database = 1", "data = 2", "data"]
  ]

-- | Kernel-source corpus: empty, values-only, and declaration-led.
srcCorpus :: [String]
srcCorpus =
  [ ""
  , "run = 1\nprintOracle = print 1\n"
  , "data Point = Pt Int Int\nrun = 1\nprintOracle = print 1\n"
  , "newtype Age = Age Int\ntype Pair = (Int, Int)\nforeign import ccall \"f\" :: Int -> IO Int\nrun = 1\nprintOracle = print 1\n"
  ]

-- ---------------------------------------------------------------------------
-- Legs
-- ---------------------------------------------------------------------------

-- | Bench-registry leg: regression (B10 names\/search agree with the
-- legacy filter shapes and independent oracles), positive (real
-- corpus kernels, duplicates resolve first-hit, report order),
-- negative (missing and empty inputs fail closed).
-- (see Note [Tier10 B3 Corpus Builders]).
legBench :: [Check]
legBench = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("names-agree", kernelNames == kernelNamesB10 allKernels)
      , ("names-shape", kernelNamesB10 allKernels == map ksName allKernels)
      , ("lookup-agree", all (\k -> lookupKernel (ksName k) == lookupKernelB10 (ksName k) allKernels) allKernels)
      , ("lookup-oracle", all (\k -> lookupKernelB10 (ksName k) allKernels == lookupBenchOracle (ksName k) allKernels) allKernels)
      , ("lookup-missing-oracle", lookupKernelB10 "no-such-kernel" allKernels == lookupBenchOracle "no-such-kernel" allKernels)
      , ("lookup-empty", lookupKernelB10 "x" [] == Nothing)
      , ("names-empty", kernelNamesB10 [] == [])
      , ("registry-count", length allKernels == 12 && length kernelNames == 12)
      ]
    positive :: [Check]
    positive =
      [ ("lookup-first", case lookupKernel "fib20" of Just k -> ksName k == "fib20" && ksExpected k == 6765; Nothing -> False)
      , ("lookup-collatz", case lookupKernelB10 "collatz27" allKernels of Just k -> ksExpected k == 111; Nothing -> False)
      , ("dup-first-wins", case take 1 allKernels of (k : _) -> lookupKernelB10 (ksName k) [k, k] == Just k; [] -> False)
      , ("names-order", take 1 kernelNames == ["fib20"] && drop 2 (take 3 kernelNames) == ["collatz27"])
      , ("lookup-all-just", all (\k -> case lookupKernel (ksName k) of Just _ -> True; Nothing -> False) allKernels)
      ]
    negative :: [Check]
    negative =
      [ ("lookup-missing", lookupKernel "no-such-kernel" == Nothing)
      , ("lookup-empty-name", lookupKernel "" == Nothing)
      , ("lookup-dup-missing", case take 1 allKernels of (k : _) -> lookupKernelB10 "zz-missing" [k, k] == Nothing; [] -> False)
      , ("names-empty-length", length (kernelNamesB10 []) == 0)
      ]

-- | Live-corpus leg: regression (B10 count\/ids\/search agree with
-- the legacy shapes and independent oracles), positive (real
-- corpus cells, exact stdout pins, the 39-cell census), negative
-- (missing benchmark, variant, and empty inputs fail closed).
-- (see Note [Tier10 B3 Live Corpus Builders]).
legLive :: [Check]
legLive = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("count-agree", liveCellCount == liveCellCountB10 allLiveCells)
      , ("count-shape", liveCellCountB10 allLiveCells == length allLiveCells)
      , ("ids-agree", liveCellIds == liveCellIdsB10 allLiveCells)
      , ("ids-shape", liveCellIdsB10 allLiveCells == map (\c -> (cellBenchmark c, cellVariant c)) allLiveCells)
      , ("lookup-agree", all (\c -> lookupLiveCell (cellBenchmark c) (cellVariant c) == lookupLiveCellB10 (cellBenchmark c) (cellVariant c) allLiveCells) allLiveCells)
      , ("lookup-oracle", all (\c -> lookupLiveCellB10 (cellBenchmark c) (cellVariant c) allLiveCells == lookupLiveOracle (cellBenchmark c) (cellVariant c) allLiveCells) allLiveCells)
      , ("lookup-missing-oracle", lookupLiveCellB10 "no-such" "no-such" allLiveCells == lookupLiveOracle "no-such" "no-such" allLiveCells)
      , ("lookup-empty", lookupLiveCellB10 "a" "b" [] == Nothing)
      , ("ids-empty", liveCellIdsB10 [] == [])
      , ("count-empty", liveCellCountB10 [] == 0)
      ]
    positive :: [Check]
    positive =
      [ ("cell-fusion", case lookupLiveCell "higher-order-pap" "fusion" of Just c -> cellExpectedStdout c == "457602102625000\n"; Nothing -> False)
      , ("cell-thunk", case lookupLiveCellB10 "thunk-sieve" "default" allLiveCells of Just c -> cellExpectedStdout c == "1223097\n"; Nothing -> False)
      , ("cell-count-39", liveCellCount == 39)
      , ("lookup-all-just", all (\c -> case lookupLiveCellB10 (cellBenchmark c) (cellVariant c) allLiveCells of Just _ -> True; Nothing -> False) allLiveCells)
      ]
    negative :: [Check]
    negative =
      [ ("lookup-missing-bid", lookupLiveCell "no-such-benchmark" "fusion" == Nothing)
      , ("lookup-missing-variant", lookupLiveCell "higher-order-pap" "no-such-variant" == Nothing)
      , ("lookup-empty-strings", lookupLiveCell "" "" == Nothing)
      ]

-- | NoFib leg: regression (B10 class\/search\/report agree with the
-- legacy filter and @(++)@ shapes, goldens, and independent
-- oracles), positive (synthetic kernels, report totals, real-corpus
-- resolution), negative (ambiguous and absent classes, duplicate
-- names, failing rows).
-- (see Note [Tier10 B3 NoFib Linearization]).
legNofib :: [Check]
legNofib = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("class-agree", all (\k -> rightName (nofibKernelClass k) == rightName (nofibKernelClassB10 k)) nofibKernels)
      , ("class-oracle", all (\k -> rightName (nofibKernelClassB10 k) == classNofibOracle k) nofibKernels)
      , ("find-agree-all", all (\k -> (nkName <$> findKernelB10 (nkName k) nofibKernels) == Just (nkName k)) nofibKernels)
      , ("find-oracle-all", all (\n -> (nkName <$> findKernelB10 n nofibKernels) == (nkName <$> findNofibOracle n nofibKernels)) (map nkName nofibKernels ++ ["bogus-unit"]))
      , ("expected-agree", all (\k -> expectedNofibValue (nkName k) == Just (nkRef k)) nofibKernels)
      , ("report-empty-golden", nofibReportJson [] == "{\"tool\":\"clr-nofib-harness\",\"target\":\"clr-unknown-net10\",\"modes\":[],\"kernels\":[],\"summary\":{\"total\":0,\"passed\":0}}")
      , ("report-delegates", nofibReportJson synRows == nofibReportJsonB10 synRows)
      , ("row-delegates", all (\r -> rowJsonB10 r "" == rowOracle r) synRows)
      , ("row-golden", rowJsonB10 synRow "" == "{\"name\":\"unit-a\",\"category\":\"unknown\",\"mode\":\"multicap\",\"expected\":3,\"actual\":3,\"pass\":true,\"dllBytes\":100}")
      ]
    positive :: [Check]
    positive =
      [ ("class-synthetic", rightName (nofibKernelClassB10 (mkNofibKernel "unit-a" [mkType "K1" ["unit-a"]])) == Just "K1")
      , ("class-legacy-agrees", rightName (nofibKernelClass (mkNofibKernel "unit-a" [mkType "K1" ["unit-a"]])) == rightName (nofibKernelClassB10 (mkNofibKernel "unit-a" [mkType "K1" ["unit-a"]])))
      , ("report-has-rows", "\"total\":2" `isInfixOf` nofibReportJson synRows && "\"passed\":1" `isInfixOf` nofibReportJson synRows)
      , ("find-first-real", case nofibKernels of (k : _) -> (nkName <$> findKernelB10 (nkName k) nofibKernels) == Just (nkName k); [] -> False)
      , ("find-modes-report", "\"multicap\"" `isInfixOf` nofibReportJson synRows)
      , ("expected-missing", expectedNofibValue "bogus-unit" == Nothing)
      ]
    negative :: [Check]
    negative =
      [ ("class-ambiguous", case nofibKernelClassB10 (mkNofibKernel "unit-a" [mkType "K1" ["unit-a"], mkType "K2" ["unit-a"]]) of Left _ -> True; Right _ -> False)
      , ("class-absent", case nofibKernelClassB10 (mkNofibKernel "unit-a" [mkType "K1" ["other"]]) of Left _ -> True; Right _ -> False)
      , ("find-dup", case take 1 nofibKernels of (k : _) -> (case findKernelB10 (nkName k) [k, k] of Nothing -> True; Just _ -> False); [] -> False)
      , ("row-fail-shape", "\"pass\":false" `isInfixOf` rowJsonB10 synRowFail "")
      ]

-- | Profiler leg: regression (B10 counts agree with the legacy
-- delegation and the unpack-based oracle), positive (overlaps,
-- empties, carrier pins, the thousand-byte run), negative
-- (over-long needles and absent carriers count zero).
-- (see Note [Tier10 B3 Single-Pass Telemetry]).
legProfiler :: [Check]
legProfiler = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("count-agree", all (\(n, h) -> countSub n h == countSubB10 n h) countCorpus)
      , ("count-oracle", all (\(n, h) -> countSubB10 n h == countOracle n h) countCorpus)
      , ("both-agree", all (\h -> countBothB10 (mkAscii "ValueTuple2") (mkAscii "ConTmcR2") h == (countSubB10 (mkAscii "ValueTuple2") h, countSubB10 (mkAscii "ConTmcR2") h)) (map snd countCorpus))
      , ("both-oracle", all (\h -> countBothB10 (mkAscii "ValueTuple2") (mkAscii "ConTmcR2") h == (countOracle (mkAscii "ValueTuple2") h, countOracle (mkAscii "ConTmcR2") h)) (map snd countCorpus))
      , ("both-carriers", countBothB10 (mkAscii "ValueTuple2") (mkAscii "ConTmcR2") (mkAscii "ValueTuple2-ConTmcR2-ValueTuple2") == (2, 1))
      ]
    positive :: [Check]
    positive =
      [ ("overlap-even", countSubB10 (mkAscii "aa") (mkAscii "aaaa") == 2)
      , ("overlap-odd", countSubB10 (mkAscii "aa") (mkAscii "aaa") == 1)
      , ("empty-needle", countSubB10 (mkAscii "") (mkAscii "abc") == 0)
      , ("empty-hay", countSubB10 (mkAscii "a") (mkAscii "") == 0)
      , ("both-empty", countBothB10 (mkAscii "") (mkAscii "") (mkAscii "") == (0, 0))
      , ("long-run", countSubB10 (mkAscii "a") (mkAscii (replicate 1000 'a')) == 1000)
      ]
    negative :: [Check]
    negative =
      [ ("needle-longer", countSubB10 (mkAscii "abcdef") (mkAscii "abc") == 0)
      , ("both-absent", countBothB10 (mkAscii "zz1") (mkAscii "zz2") (mkAscii "abcabc") == (0, 0))
      , ("both-empty-hay", countBothB10 (mkAscii "a") (mkAscii "b") (mkAscii "") == (0, 0))
      ]

-- | Oracle-builder leg: regression (B10 probe\/partition\/rendering
-- agree with the legacy two-filter and 'unlines' shapes),
-- positive (declaration prefixes, module shape, newline
-- termination), negative (empty sources stay total, boundaries).
-- (see Note [Tier10 B3 Oracle Builders]).
legCommon :: [Check]
legCommon = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("probe-agree", all (\s -> isTopDeclB10 s == isTopDeclOracle s) (concat lineCorpus))
      , ("partition-agree", all (\ls -> partitionTopB10 ls == (filter isTopDeclB10 ls, filter (not . isTopDeclB10) ls)) lineCorpus)
      , ("unlines-agree", all (\ls -> unlinesB10 ls "" == unlines ls) lineCorpus)
      , ("source-delegates", all (\src -> mkNativeSource src == mkNativeSourceB10 src) srcCorpus)
      ]
    positive :: [Check]
    positive =
      [ ("probe-data", isTopDeclB10 "data Foo = Bar")
      , ("probe-newtype", isTopDeclB10 "newtype Age = Age Int")
      , ("probe-type", isTopDeclB10 "type Pair = (Int, Int)")
      , ("probe-foreign", isTopDeclB10 "foreign import ccall \"foo\" :: Int -> IO Int")
      , ("probe-value", not (isTopDeclB10 "run = 42") && not (isTopDeclB10 "") && not (isTopDeclB10 "database = 1"))
      , ("source-module", "module Main (main) where" `isInfixOf` mkNativeSourceB10 "run = 1\nprintOracle = print 1\n")
      , ("source-newline", "\n" `isSuffixOf` mkNativeSourceB10 "run = 1\n")
      ]
    negative :: [Check]
    negative =
      [ ("source-empty-total", not (null (mkNativeSourceB10 "")) && mkNativeSourceB10 "" == mkNativeSource "")
      , ("partition-boundary", partitionTopB10 ["", "data X", " "] == (["data X"], ["", " "]))
      , ("unlines-boundary", unlinesB10 [] "" == "" && unlinesB10 [""] "" == "\n")
      ]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

-- | Expected total assertion count (kept exact: the triad asserts it).
expectedAsserts :: Int
expectedAsserts = 17 + 17 + 19 + 14 + 14

-- | Run the five triad legs and check the exact tally.
runTally :: IO ()
runTally = do
  (a1, f1) <- runLeg "mb-clr-tier10-b3-bench" legBench
  (a2, f2) <- runLeg "mb-clr-tier10-b3-live" legLive
  (a3, f3) <- runLeg "mb-clr-tier10-b3-nofib" legNofib
  (a4, f4) <- runLeg "mb-clr-tier10-b3-profiler" legProfiler
  (a5, f5) <- runLeg "mb-clr-tier10-b3-common" legCommon
  let total = a1 + a2 + a3 + a4 + a5
      failed = f1 + f2 + f3 + f4 + f5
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
      putStrLn ("usage: mb-clr-tier10-b3-check: " ++ show _other)
      exitFailure
