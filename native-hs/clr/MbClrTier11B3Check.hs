-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification for the @mb-clr-tier11-b3@ slice:
-- B11 driver\/descriptor\/report\/routing linearization for the
-- unified CLR backend: first-hit RID search, sorted-merge closure
-- splits, reversed-accumulator argument parsing, first-hit routing
-- stripping, single-pass case-fold probes, and 'ShowS'
-- difference-list bundle, descriptor, preview, and JSON rendering.
--
-- The slice adds general-purpose, benchmark-agnostic optimizations
-- (INV-QUAL-006: no benchmark-name special-casing):
--
-- * 'isRoutingB11' \/ 'stripRoutingB11' \/
--   'normalizeDaemonRequestB11': O(1)-reject routing predicates and
--   one-pass routing stripping behind the exact legacy request
--   shape (see Note [Tier11 B3 Daemon Routing]);
-- * 'clrLeakedHostMacrosB11' \/ 'renderCppDefinesB11': single-pass
--   hostile-macro census and 'ShowS' @-D@ rendering behind the
--   exact legacy probe shapes (see Note [Tier11 B3 Target Probes]);
-- * 'parseXLangB11' \/ 'hasSrcSuffixB11' \/
--   'isSuffixOfFoldCaseB11' \/ 'parseClrArgsB11': allocation-free
--   language and suffix probes plus reversed-accumulator argument
--   parsing behind the exact legacy driver shapes
--   (see Note [Tier11 B3 Driver Linearization]);
-- * 'runtimeConfigJsonB11' \/ 'depsJsonB11' \/
--   'launcherScriptB11' \/ 'clrInfoTextB11' \/
--   'nativeManifestB11': single-pass bundle text builders behind the
--   exact legacy bundle shapes
--   (see Note [Tier11 B3 Driver Linearization]);
-- * 'parseRidB11' \/ 'minusSortedB11' \/ 'intersectSortedB11' \/
--   'rootDescriptorXmlB11': first-hit RID search, linear closure
--   merges, and 'ShowS' descriptor rendering behind the exact
--   legacy ILC shapes (see Note [Tier11 B3 ILC Linearization]);
-- * 'bundleNotesTextB11' \/ 'emitPreviewB11': fused note-text
--   preview behind the exact legacy bundle shapes
--   (see Note [Tier11 B3 Emitter Preview]);
-- * 'jsonEscapeB11' \/ 'intercalateB11' \/ 'totalsB11' \/
--   'renderKernelRowB11' \/ 'renderCellB11' \/
--   'renderKernelRowsB11' \/ 'renderCellsB11': single-pass escape,
--   join, census, and streaming builders behind the exact legacy
--   JSON shapes (see Note [Tier11 B3 JSON Builders]).
--
-- Every leg prints @Pass@\/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: regression pins (B11 shapes present, value-identical to the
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
-- >   -main-is Main native-hs/clr/MbClrTier11B3Check.hs \
-- >   -outputdir <work>/obj -o <work>/mb-clr-tier11-b3-check
module Main (main) where

import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.List (isInfixOf, isSuffixOf, sort)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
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
import ClrBenchCorpus
  ( KernelSpec (..)
  , allKernels
  , kernelEntry
  )
import ClrCompilerDaemon
  ( DaemonConfig (..)
  , DaemonMode (..)
  , DaemonRequest (..)
  , allDigitsB9
  , daemonCacheSize
  , insertDaemonCache
  , isRoutingB11
  , lookupDaemonCache
  , newDaemonCache
  , normalizeDaemonRequest
  , normalizeDaemonRequestB11
  , parseDaemonArgs
  , stripRoutingB11
  )
import ClrCompilerMain
  ( ClrOptions (..)
  , StopMode (..)
  , bundleFileNames
  , clrInfoText
  , clrInfoTextB11
  , depsJson
  , depsJsonB11
  , hasSrcSuffixB11
  , isSuffixOfFoldCaseB11
  , launcherScript
  , launcherScriptB11
  , nativeManifest
  , nativeManifestB11
  , parseClrArgs
  , parseClrArgsB11
  , parseXLangB11
  , runtimeConfigJson
  , runtimeConfigJsonB11
  , srcSuffixesB11
  )
import ClrIlcPipeline
  ( allTargetRids
  , intersectSortedB11
  , minusSortedB11
  , parseRid
  , parseRidB11
  , ridName
  , rootDescriptorXmlB3
  , rootDescriptorXmlB11
  , rootDescriptorXmlB3Checked
  , sortedNubB8
  )
import ClrLiveExeEmitter
  ( LiveBundle (..)
  , bundleNotesB9
  , bundleNotesTextB11
  , emitPreviewB11
  , emitRealKernel
  , kernelPInvoke
  )
import ClrLiveKernelCommon (RealKernel (..))
import ClrPerfJsonEmitter
  ( DotnetInfo (..)
  , TotalsB11 (..)
  , intercalateB11
  , jsonEscape
  , jsonEscapeB11
  , renderCellB11
  , renderCellsB11
  , renderKernelRowB11
  , renderDashboardPreview
  , renderFullReport
  , renderKernelRowsB11
  , renderTotals
  , renderTotalsB11
  , totalsB11
  )
import ClrTargetInfo
  ( clrAotTriple
  , clrCppDefines
  , clrInfoFields
  , clrLeakedHostMacros
  , clrLeakedHostMacrosB11
  , clrTargetTriple
  , clrValidateTarget
  , hostileHostMacros
  , isAotProgName
  , parseNatB9
  , renderCppDefinesB11
  )
import ClrTelemetryProfiler
  ( KernelTelemetry (..)
  , NodeCounts (..)
  , PassLevel (..)
  , StaticMetrics (..)
  , heapAllocSites
  , zeroNodes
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

-- ---------------------------------------------------------------------------
-- Independent oracles (reimplementations of the legacy shapes)
-- ---------------------------------------------------------------------------

-- | Legacy routing-predicate shape: four full-string comparisons.
isRoutingOracle :: String -> Bool
isRoutingOracle a =
  a == "--daemon" || a == "--daemon-serve"
  || a == "--stop-daemon" || a == "--daemon-status"

-- | Legacy routing-strip shape: filter with the negated predicate.
stripOracle :: [String] -> [String]
stripOracle = filter (not . isRoutingOracle)

-- | Legacy suffix-probe shape: one 'isSuffixOf' per suffix over the
-- lowered whole-string copy.
hasSrcSuffixOracle :: String -> Bool
hasSrcSuffixOracle f =
  any (`isSuffixOf` map toLower f) srcSuffixesB11

-- | Legacy language-match shape: lower the whole token, then match
-- (guarded, with no catch-all, exactly as the legacy case decided).
parseXLangOracle :: String -> Either String (Maybe String)
parseXLangOracle raw
  | lowered == "hs" = Right (Just "hs")
  | lowered == "lhs" = Right (Just "lhs")
  | lowered == "c" = Right (Just "c")
  | lowered == "jstg" = Right (Just "jstg")
  | lowered == "mstg" = Right (Just "mstg")
  | lowered == "bmstg" = Right (Just "bmstg")
  | lowered == "il" = Right (Just "il")
  | lowered == "cs" = Right (Just "cs")
  | lowered == "dll" = Right (Just "dll")
  | lowered == "none" = Right Nothing
  | otherwise = Left ("unknown -x language: " ++ raw)
  where
    lowered = map toLower raw

-- | Legacy cold-split shape: one 'elem' scan per cold element.
minusOracle :: [String] -> [String] -> [String]
minusOracle cold hot = [c | c <- cold, c `notElem` hot]

-- | Legacy overlap shape: one 'elem' scan per cold element.
intersectOracle :: [String] -> [String] -> [String]
intersectOracle cold hot = [c | c <- cold, c `elem` hot]

-- | Legacy escape shape: one intermediate string per character.
escapeOracle :: String -> String
escapeOracle s = '"' : concatMap escChar s ++ "\""
  where
    escChar '"' = "\\\""
    escChar '\\' = "\\\\"
    escChar '\n' = "\\n"
    escChar '\r' = "\\r"
    escChar '\t' = "\\t"
    escChar c
      | c < ' ' = "\\u" ++ hexOracle (fromEnum c)
      | otherwise = [c]
    hexOracle n =
      map hexDig (map (`mod` 16) [n `div` 4096, n `div` 256, n `div` 16, n])
    hexDig d
      | d < 10 = toEnum (fromEnum '0' + d)
      | otherwise = toEnum (fromEnum 'a' + d - 10)

-- | Legacy separator-join shape: recursive re-append.
joinOracle :: String -> [String] -> String
joinOracle _ [] = ""
joinOracle _ [x] = x
joinOracle sep (x : xs) = x ++ sep ++ joinOracle sep xs

-- | Legacy totals shape: one traversal per metric.
totalsOracle :: [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> TotalsB11
totalsOracle rows = TotalsB11
  (length rows)
  (sum [snd (ktEval t0) | (_, t0, _) <- rows])
  (sum [snd (ktEval t6) | (_, _, t6) <- rows])
  (sum [smInstrs (ktStatic t0) | (_, t0, _) <- rows])
  (sum [smInstrs (ktStatic t6) | (_, _, t6) <- rows])
  (sum [smCilBytes (ktStatic t0) | (_, t0, _) <- rows])
  (sum [smCilBytes (ktStatic t6) | (_, _, t6) <- rows])
  (sum [smTail (ktStatic t6) | (_, _, t6) <- rows])
  (sum [heapAllocSites (ktNodes t0) | (_, t0, _) <- rows])
  (sum [heapAllocSites (ktNodes t6) | (_, _, t6) <- rows])

-- ---------------------------------------------------------------------------
-- Daemon routing leg
-- ---------------------------------------------------------------------------

-- | Routing corpus: real daemon vectors, near-miss suffixes, and
-- O(1)-reject shapes (no leading dashes, single dash, empty).
routingCorpus :: [[String]]
routingCorpus =
  [ []
  , ["--daemon"]
  , ["--daemon-serve"]
  , ["--stop-daemon"]
  , ["--daemon-status"]
  , ["--daemon", "--daemon-serve", "--stop-daemon", "--daemon-status"]
  , ["-o", "out.dll", "--daemon", "app.dll", "--stop-daemon"]
  , ["--socket=/tmp/s", "--daemon-idle-secs", "30"]
  , ["app.dll"]
  , ["-o"]
  , ["-"]
  , ["--"]
  , ["--daemonx"]
  , ["--daemon-serve-extra"]
  , ["--stop-daemon2"]
  , ["---daemon"]
  , ["-daemon"]
  , ["x", "--daemon", "", "--daemon-status", " "]
  , concat (replicate 200 ["-o", "--daemon", "a.dll"])
  ]

-- | Daemon leg: regression (B11 routing agrees with the legacy
-- filter and predicate shapes and the independent oracles),
-- positive (real daemon vectors, cache behavior, O(1) rejects),
-- negative (routing-only requests, corrupt idle values).
-- (see Note [Tier11 B3 Daemon Routing]).
legDaemon :: [Check]
legDaemon = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("routing-agree"
        , all (\a -> isRoutingB11 a == isRoutingOracle a) (concat routingCorpus))
      , ("strip-agree"
        , all (\argv -> stripRoutingB11 argv == stripOracle argv) routingCorpus)
      , ("normalize-delegates"
        , all (\argv -> normalizeDaemonRequest "/repo" argv [("K", "V")]
            == normalizeDaemonRequestB11 "/repo" argv [("K", "V")]) routingCorpus)
      , ("strip-shape"
        , stripRoutingB11 ["a", "--daemon", "b", "--stop-daemon"] == ["a", "b"])
      , ("normalize-shape"
        , normalizeDaemonRequest "/repo" ["--daemon", "x"] []
          == DaemonRequest "/repo" ["x"] [])
      , ("normalize-env"
        , drEnv (normalizeDaemonRequestB11 "/c" ["a"] [("A", "1")]) == [("A", "1")])
      ]
    positive :: [Check]
    positive =
      [ ("socket-equals"
        , case parseDaemonArgs ["--socket=/tmp/s"] of
            DaemonConfig ModeDirect (Just "/tmp/s") Nothing [] -> True
            _other -> False)
      , ("serve-idle"
        , case parseDaemonArgs ["--daemon-serve", "--daemon-idle-secs", "45"] of
            DaemonConfig ModeServe Nothing (Just 45) [] -> True
            _other -> False)
      , ("remaining-order"
        , dcRemainingArgs (parseDaemonArgs ["b", "a", "--daemon", "c"]) == ["b", "a", "c"])
      , ("digits-pins"
        , allDigitsB9 "600" && allDigitsB9 "0" && not (allDigitsB9 "")
          && not (allDigitsB9 "6a0") && not (allDigitsB9 " 12"))
      , ("reject-nodash"
        , not (isRoutingB11 "app.dll") && not (isRoutingB11 "-o")
          && not (isRoutingB11 "") && not (isRoutingB11 "--"))
      , ("cache-basic"
        , let c0 = newDaemonCache
              c1 = insertDaemonCache "m" "bytes" c0
          in daemonCacheSize c0 == 0
            && daemonCacheSize c1 == 1
            && lookupDaemonCache "m" c1 == Just "bytes"
            && lookupDaemonCache "missing" c1 == Nothing)
      ]
    negative :: [Check]
    negative =
      [ ("routing-only-empty"
        , stripRoutingB11 ["--daemon", "--stop-daemon"] == [])
      , ("normalize-routing-only"
        , drArgv (normalizeDaemonRequestB11 "/c" ["--daemon-serve"] []) == [])
      , ("idle-corrupt-default"
        , case parseDaemonArgs ["--daemon", "--daemon-idle-secs", "soon"] of
            DaemonConfig ModeServe Nothing Nothing [] -> True
            _other -> False)
      , ("near-miss-kept"
        , stripRoutingB11 ["--daemonx", "--stop-daemon2"] == ["--daemonx", "--stop-daemon2"])
      ]

-- ---------------------------------------------------------------------------
-- Target probe leg
-- ---------------------------------------------------------------------------

-- | Definition-list corpus: hostile macros in both orders, benign
-- macros, duplicates, empties, and a thousand-entry run.
defsCorpus :: [[String]]
defsCorpus =
  [ []
  , ["clr_HOST_ARCH"]
  , ["x86_64_HOST_ARCH"]
  , ["aarch64_HOST_ARCH", "darwin_HOST_OS"]
  , ["darwin_HOST_OS", "aarch64_HOST_ARCH"]
  , ["linux_HOST_OS", "clr_HOST_ARCH", "mingw32_HOST_OS", "net10_HOST_OS"]
  , ["x86_64_HOST_ARCH", "aarch64_HOST_ARCH", "darwin_HOST_OS", "linux_HOST_OS", "mingw32_HOST_OS"]
  , ["x86_64_HOST_ARCH", "x86_64_HOST_ARCH", "clr_HOST_ARCH"]
  , ["", " ", "X86_64_HOST_ARCH", "x86_64_HOST_ARC"]
  , replicate 1000 "clr_HOST_ARCH" ++ ["linux_HOST_OS"]
  ]

-- | Target leg: regression (B11 census and rendering agree with the
-- legacy filter and 'unlines' shapes), positive (hostile order,
-- real bindist probes, boundary defines), negative (empty inputs,
-- near-miss macros stay silent).
-- (see Note [Tier11 B3 Target Probes]).
legTarget :: [Check]
legTarget = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("hostile-list-pinned"
        , hostileHostMacros == ["x86_64_HOST_ARCH", "aarch64_HOST_ARCH", "darwin_HOST_OS", "linux_HOST_OS", "mingw32_HOST_OS"])
      , ("leaks-agree"
        , all (\defs -> clrLeakedHostMacros defs == clrLeakedHostMacrosB11 defs) defsCorpus)
      , ("leaks-shape"
        , clrLeakedHostMacrosB11 ["linux_HOST_OS", "x", "darwin_HOST_OS"]
          == ["darwin_HOST_OS", "linux_HOST_OS"])
      , ("defines-agree"
        , renderCppDefinesB11 False "" == unlines (clrCppDefines False)
          && renderCppDefinesB11 True "" == unlines (clrCppDefines True))
      , ("defines-aot-line"
        , "-Dclr_aot_HOST_ABI=1\n" `isInfixOf` renderCppDefinesB11 True "")
      , ("target-roundtrip"
        , clrTargetTriple == "clr-unknown-net10" && clrAotTriple == "clr-unknown-net10-aot")
      ]
    positive :: [Check]
    positive =
      [ ("aot-prog"
        , isAotProgName "clr-unknown-net10-aot-ghc"
          && isAotProgName "/bindist/bin/clr-unknown-net10-aot-ghc"
          && not (isAotProgName "clr-unknown-net10-ghc"))
      , ("prog-case-fold"
        , isAotProgName "CLR-UNKNOWN-NET10-AOT-GHC")
      , ("nat-pins"
        , parseNatB9 "10" == Just 10 && parseNatB9 "007" == Just 7
          && parseNatB9 "" == Nothing && parseNatB9 "1a" == Nothing)
      , ("validate-target"
        , clrValidateTarget "10" == Right 10
          && isLeftE (clrValidateTarget "9")
          && isLeftE (clrValidateTarget "")
          && isLeftE (clrValidateTarget "ten"))
      , ("info-fields"
        , ("Target platform", "clr-unknown-net10") `elem` clrInfoFields False)
      ]
    negative :: [Check]
    negative =
      [ ("leaks-empty", clrLeakedHostMacrosB11 [] == [])
      , ("leaks-benign", clrLeakedHostMacros ["clr_HOST_ARCH", "net10_HOST_OS"] == [])
      , ("leaks-near-miss"
        , clrLeakedHostMacrosB11 ["X86_64_HOST_ARCH", "x86_64_HOST_ARC", ""] == [])
      , ("leaks-long-run"
        , clrLeakedHostMacrosB11 (replicate 1000 "clr_HOST_ARCH") == [])
      ]

-- ---------------------------------------------------------------------------
-- Driver argument leg
-- ---------------------------------------------------------------------------

-- | Suffix corpus: exact, folded-case, multi-dot, dash-led, and
-- non-suffix shapes.
suffixCorpus :: [String]
suffixCorpus =
  [ ""
  , "app.hs"
  , "APP.HS"
  , "Prog.LhS"
  , "x.C"
  , "m.JSTG"
  , "m.Mstg"
  , "m.IL"
  , "m.Cs"
  , "m.DLL"
  , "noext"
  , "app.hsx"
  , "app.ahs"
  , ".hs"
  , "-o"
  , "-fclr-main=Main.main"
  , "dir/app.hs"
  , "a.b.c.hs"
  , "app.HS "
  , concat (replicate 500 "x") ++ ".hs"
  ]

-- | Language corpus: every known language in mixed case, plus the
-- unknown and empty shapes.
xlangCorpus :: [String]
xlangCorpus =
  ["hs", "HS", "Hs", "lhs", "LHS", "c", "C", "jstg", "JSTG", "mstg",
   "MSTG", "il", "IL", "cs", "CS", "dll", "DLL", "none", "NONE",
   "", "haskell", "hsx", " none", "hs "]

-- | Argument-vector corpus: every driver branch, long runs, and
-- pending-override shapes.
argsCorpus :: [[String]]
argsCorpus =
  [ []
  , ["--info"]
  , ["-E", "app.hs"]
  , ["-C", "app.hs"]
  , ["-c", "-o", "out.o", "app.hs"]
  , ["-odir", "od", "-hidir", "hi", "app.hs"]
  , ["--mstg-out", "m.mstg", "-ddump-mstg", "app.hs"]
  , ["--jstg-out", "j.jstg", "-ddump-jstg", "app.hs"]
  , ["-fclr-main", "Main.main", "app.hs"]
  , ["-fclr-main=Main.main", "app.hs"]
  , ["-optclr", "a", "-optclr", "b", "app.hs"]
  , ["-with-rtsopts", "-N1 -N2", "app.hs"]
  , ["-with-rtsopts=-N1 -N2", "app.hs"]
  , ["-fclr-target=10", "app.hs"]
  , ["-fclr-target=11", "app.hs"]
  , ["-fclr-ref=A.dll", "-fclr-ref", "B.dll", "app.hs"]
  , ["-x", "hs", "prog.lhs"]
  , ["-x", "none", "app.hs"]
  , ["-Dclr_HOST_ARCH=1", "app.hs"]
  , ["a.hs", "b.HS", "c.il"]
  , ["-x", "cs", "a.cs", "b.cs", "-x", "hs", "c.hs"]
  , ["-with-rtsopts", "", "app.hs"]
  , concat [["-optclr", "a" ++ show n] | n <- [1 .. 50 :: Int]] ++ ["app.hs"]
  , concat [["-fclr-ref=R" ++ show n ++ ".dll"] | n <- [1 .. 50 :: Int]] ++ ["app.hs"]
  ]

-- | Driver-args leg: regression (B11 parsing, suffix, and language
-- probes agree with the legacy walks and independent oracles over
-- the full corpus), positive (real driver vectors with exact
-- options), negative (unknown flags, missing arguments, refused
-- targets and macros fail closed with exact messages).
-- (see Note [Tier11 B3 Driver Linearization]).
legDriverArgs :: [Check]
legDriverArgs = regression ++ positive ++ negative
  where
    progs = ["clr-unknown-net10-ghc", "clr-unknown-net10-aot-ghc"]
    regression :: [Check]
    regression =
      [ ("suffixes-pinned"
        , srcSuffixesB11 == [".hs", ".lhs", ".c", ".jstg", ".mstg", ".bmstg", ".il", ".cs", ".dll"])
      , ("suffix-agree"
        , all (\f -> hasSrcSuffixB11 f == hasSrcSuffixOracle f) suffixCorpus)
      , ("suffix-end-agree"
        , all (\suf -> isSuffixOfFoldCaseB11 ("pre" ++ suf) suf) srcSuffixesB11)
      , ("xlang-agree"
        , all (\raw -> parseXLangB11 raw == parseXLangOracle raw) xlangCorpus)
      , ("parse-agree"
        , all (\argv -> all (\prog -> parseClrArgs prog argv
            == parseClrArgsB11 prog argv) progs) argsCorpus)
      , ("parse-is-aot"
        , all (\argv -> fmap optIsAot (parseClrArgsB11 "x-clr-unknown-net10-aot-ghc" argv)
            == Right True) [["a.hs"], ["--info"]])
      ]
    positive :: [Check]
    positive =
      [ ("parse-out-sources"
        , parseClrArgsB11 "clr-unknown-net10-ghc" ["-o", "out", "a.hs", "b.HS"]
          == (let base = emptyBase False
              in Right base { optOut = Just "out"
                           , optSources = ["a.hs", "b.HS"] }))
      , ("parse-rtsopts-words"
        , fmap optRtsOpts (parseClrArgsB11 "clr-unknown-net10-ghc"
            ["-with-rtsopts", "-N1 -N2", "a.hs"]) == Right ["-N1", "-N2"])
      , ("parse-refs-order"
        , fmap optClrRefs (parseClrArgsB11 "clr-unknown-net10-ghc"
            ["-fclr-ref=A.dll", "-fclr-ref", "B.dll"]) == Right ["A.dll", "B.dll"])
      , ("parse-x-override"
        , fmap (\o -> (optXOverrides o, optSources o)) (parseClrArgsB11 "clr-unknown-net10-ghc"
            ["-x", "cs", "a.cs"]) == Right ([("a.cs", "cs")], ["a.cs"]))
      , ("xlang-table"
        , parseXLangB11 "HS" == Right (Just "hs")
          && parseXLangB11 "None" == Right Nothing
          && parseXLangB11 "DLL" == Right (Just "dll"))
      , ("stop-modes"
        , fmap optStop (parseClrArgsB11 "clr-unknown-net10-ghc" ["-E", "a.hs"])
            == Right StopPreprocess
          && fmap optStop (parseClrArgsB11 "clr-unknown-net10-ghc" ["-c", "a.hs"])
            == Right StopDll
          && fmap optStop (parseClrArgsB11 "clr-unknown-net10-ghc" ["a.hs"])
            == Right StopLink)
      ]
    negative :: [Check]
    negative =
      [ ("unknown-flag"
        , parseClrArgsB11 "clr-unknown-net10-ghc" ["--frobnicate"]
          == Left "unknown flag: --frobnicate")
      , ("missing-ref-arg"
        , parseClrArgsB11 "clr-unknown-net10-ghc" ["-fclr-ref"] == Left "missing argument to -fclr-ref")
      , ("missing-x-arg"
        , parseClrArgsB11 "clr-unknown-net10-ghc" ["-x"] == Left "missing argument to -x")
      , ("bad-x-lang"
        , parseClrArgsB11 "clr-unknown-net10-ghc" ["-x", "haskell"]
          == Left "unknown -x language: haskell")
      , ("bad-target"
        , isLeftE (parseClrArgsB11 "clr-unknown-net10-ghc" ["-fclr-target=9", "a.hs"])
          && isLeftE (parseClrArgsB11 "clr-unknown-net10-ghc" ["-fclr-target=ten", "a.hs"]))
      , ("leaked-macro"
        , parseClrArgsB11 "clr-unknown-net10-ghc" ["-Dx86_64_HOST_ARCH", "a.hs"]
          == Left "refuses host macro -Dx86_64_HOST_ARCH: x86_64_HOST_ARCH")
      ]

-- | Baseline options for golden comparisons (not exported, so the
-- leg rebuilds the record through the parser defaults).
emptyBase :: Bool -> ClrOptions
emptyBase isAot = case parseClrArgsB11 prog [] of
  Right o -> o
  Left _err -> error "emptyBase: empty argv must parse"
  where
    prog = if isAot then "clr-unknown-net10-aot-ghc" else "clr-unknown-net10-ghc"

-- ---------------------------------------------------------------------------
-- Driver render leg
-- ---------------------------------------------------------------------------

-- | Application-name corpus: plain, dotted, quoted, empty, and a
-- long name.
appCorpus :: [String]
appCorpus =
  [ "app"
  , "Bench.Program"
  , "a\"b"
  , "back\\slash"
  , ""
  , "uni-\x03bb"
  , concat (replicate 200 "app")
  ]

-- | Driver-render leg: regression (B11 builders equal the legacy
-- entry points), positive (exact pinned bundle goldens),
-- negative (quoting and empty inputs stay total).
-- (see Note [Tier11 B3 Driver Linearization]).
legDriverRender :: [Check]
legDriverRender = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("runtimeconfig-agree"
        , all (\app -> runtimeConfigJson app == runtimeConfigJsonB11 app "") appCorpus)
      , ("deps-agree"
        , all (\app -> depsJson app == depsJsonB11 app "") appCorpus)
      , ("launcher-agree"
        , all (\app -> launcherScript app == launcherScriptB11 app "") appCorpus)
      , ("manifest-agree"
        , all (\libs -> nativeManifest libs == nativeManifestB11 libs "")
          [[], ["a.dll"], ["x/y.dll", "a.dll"]])
      , ("info-agree"
        , clrInfoText False == clrInfoTextB11 False ""
          && clrInfoText True == clrInfoTextB11 True "")
      ]
    positive :: [Check]
    positive =
      [ ("runtimeconfig-golden"
        , runtimeConfigJsonB11 "app" ""
          == "{\"runtimeOptions\":{\"tfm\":\"net10.0\",\"framework\":{\"name\":\"Microsoft.NETCore.App\",\"version\":\"10.0.0\"},\"app\":\"app\"}}")
      , ("deps-golden"
        , depsJsonB11 "app" ""
          == "{\"runtimeTarget\":{\"name\":\".NETCoreApp,Version=v10.0\"},\"targets\":{\".NETCoreApp,Version=v10.0\":{\"app\":{\"runtime\":{\"app.dll\":{}}}}}}")
      , ("launcher-golden"
        , launcherScriptB11 "app" ""
          == "#!/bin/sh\nexec dotnet exec \"$(dirname \"$0\")/app.dll\" \"$@\"\n")
      , ("manifest-golden"
        , nativeManifestB11 ["a.dll"] "" == "runtimes/linux-x64/native/\na.dll\n")
      , ("bundle-names"
        , bundleFileNames "app"
          == ["app.dll", "app.runtimeconfig.json", "app.deps.json", "META-INF/native-manifest.txt", "app"])
      , ("info-lines"
        , length (lines (clrInfoTextB11 False "")) == 5
          && "Target platform = \"clr-unknown-net10\"" `isInfixOf` clrInfoTextB11 False "")
      ]
    negative :: [Check]
    negative =
      [ ("quote-escaped"
        , "a\\\"b" `isInfixOf` runtimeConfigJsonB11 "a\"b" ""
          && not ("\"app\":\"a\"b\"" `isInfixOf` runtimeConfigJsonB11 "a\"b" "")
          && "{\"a\"b\":" `isInfixOf` depsJsonB11 "a\"b" "")
      , ("empty-app-total"
        , runtimeConfigJsonB11 "" "" == runtimeConfigJson ""
          && launcherScriptB11 "" "" == launcherScript "")
      , ("manifest-empty-total"
        , nativeManifestB11 [] "" == "runtimes/linux-x64/native/\n")
      ]

-- ---------------------------------------------------------------------------
-- ILC descriptor leg
-- ---------------------------------------------------------------------------

-- | Closure-set corpus: disjoint, overlapping, duplicated, empty,
-- and Character-heavy sets.
closureCorpus :: [([String], [String])]
closureCorpus =
  [ ([], [])
  , (["Thunk"], [])
  , ([], ["Cold"])
  , (["Thunk", "Pap"], ["ColdA", "ColdB"])
  , (["B", "A", "A"], ["D", "C", "C", "A"])
  , (["X"], ["X"])
  , (["A", "B", "C"], ["B", "C", "D"])
  , (sort ["z", "a", "m", "a"], sort ["m", "q", "a"])
  ]

-- | RID corpus: all six canonical names plus near-miss shapes.
ridCorpus :: [String]
ridCorpus =
  map ridName allTargetRids
  ++ ["", "osx-arm", "win-x64 ", "OSX-ARM64", "linux-x64-extra", "win-x86", "osx-arm64\n"]

-- | ILC leg: regression (B11 search, merges, and rendering agree
-- with the legacy filter, 'elem', and @(++)@ shapes and the
-- independent oracles), positive (real six-RID parsing, cold
-- trimming pins, real-corpus descriptor shape), negative (empty
-- app names and hot\/cold overlap fail closed, unknown RIDs).
-- (see Note [Tier11 B3 ILC Linearization]).
legIlc :: [Check]
legIlc = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("rid-agree"
        , all (\s -> parseRid s == parseRidB11 s) ridCorpus)
      , ("rid-all-six"
        , all (\r -> parseRidB11 (ridName r) == Just r) allTargetRids)
      , ("minus-agree"
        , all (\(hot, cold) -> minusSortedB11 (sortedNubB8 cold) (sortedNubB8 hot)
            == minusOracle (sortedNubB8 cold) (sortedNubB8 hot)) closureCorpus)
      , ("intersect-agree"
        , all (\(hot, cold) -> intersectSortedB11 (sortedNubB8 cold) (sortedNubB8 hot)
            == intersectOracle (sortedNubB8 cold) (sortedNubB8 hot)) closureCorpus)
      , ("descriptor-agree"
        , all (\(hot, cold) -> rootDescriptorXmlB11 "app" ["E"] ["F"] hot cold ""
            == rootDescriptorXmlB3 "app" ["E"] ["F"] hot cold) closureCorpus
          && rootDescriptorXmlB11 "a<b>&\"'" [] [] ["H"] ["C"] ""
            == rootDescriptorXmlB3 "a<b>&\"'" [] [] ["H"] ["C"])
      , ("checked-agree"
        , all (\(hot, cold) -> rootDescriptorXmlB3Checked "app" [] [] hot cold
            == Right (rootDescriptorXmlB3 "app" [] [] hot cold))
          (filter (\(hot, cold) -> null (intersectOracle (sortedNubB8 cold) (sortedNubB8 hot))) closureCorpus))
      ]
    positive :: [Check]
    positive =
      [ ("rid-names"
        , map ridName allTargetRids
          == ["osx-arm64", "osx-x64", "linux-x64", "linux-arm64", "win-x64", "win-arm64"])
      , ("cold-trimmed"
        , let doc = rootDescriptorXmlB3 "app" ["E"] [] ["Hot"] ["Cold"]
          in "      <Type Name=\"GhcClr.Rts.Hot\" Preserve=\"all\" />\n" `isInfixOf` doc
            && "      <Type Name=\"GhcClr.Rts.Cold\" />\n" `isInfixOf` doc
            && not ("Cold\" Preserve" `isInfixOf` doc))
      , ("hot-wins-total"
        , let doc = rootDescriptorXmlB3 "app" [] [] ["Both"] ["Both", "Cold"]
          in "      <Type Name=\"GhcClr.Rts.Both\" Preserve=\"all\" />\n" `isInfixOf` doc)
      , ("descriptor-ends-newline"
        , "\n" `isSuffixOf` rootDescriptorXmlB3 "app" [] [] [] [])
      , ("descriptor-header"
        , "<?xml version=\"1.0\" encoding=\"utf-8\"?>\n" `isInfixOf`
          rootDescriptorXmlB3 "app" [] [] [] [])
      ]
    negative :: [Check]
    negative =
      [ ("checked-empty-app"
        , rootDescriptorXmlB3Checked "" [] [] [] [] == Left "refusing empty app name for B3 root descriptor")
      , ("checked-overlap"
        , rootDescriptorXmlB3Checked "app" [] [] ["Both"] ["Both", "Cold"]
          == Left "refusing hot/cold closure overlap: Both")
      , ("rid-unknown"
        , parseRidB11 "" == Nothing
          && parseRidB11 "OSX-ARM64" == Nothing
          && parseRidB11 "win-x86" == Nothing)
      , ("minus-empty"
        , minusSortedB11 ([] :: [String]) [] == []
          && intersectSortedB11 ([] :: [String]) [] == [])
      , ("minus-boundary"
        , minusSortedB11 ["a"] ["a", "b"] == []
          && minusSortedB11 ["c"] ["a", "b"] == ["c"]
          && intersectSortedB11 ["a"] ["a", "b"] == ["a"])
      ]

-- ---------------------------------------------------------------------------
-- Emitter preview leg
-- ---------------------------------------------------------------------------

-- | A static method with no locals.
plainMethod :: String -> CilType -> [CilInstr] -> CilMethod
plainMethod name ret body =
  CilMethod name ret [] True True False True [] Nothing body Nothing False

-- | One class holding the given methods.
mkType :: String -> [CilMethod] -> CilTypeDef
mkType name methods =
  CilTypeDef "T11" name True False False sysObject [] methods

-- | A minimal kernel fixture: the program type carries the given
-- methods, the extras ride along, and the oracle stdout is the given
-- text. The assembly is a writer-valid image holding one constant
-- method (refusal legs never reach it; success legs emit it).
mkKernel :: String -> String -> [CilMethod] -> [CilTypeDef] -> RealKernel
mkKernel app out progMethods extras = RealKernel
  { rkBenchmark = "k"
  , rkVariant = "v"
  , rkApp = app
  , rkProgram = mkType "Program" progMethods
  , rkExtraTypes = extras
  , rkAssembly = CilAssembly "MbClrTier11B3" version0000
      [mkType "AsmProgram" [plainMethod "Run" TInt32 [ILdcI4 1, IRet]]] Nothing
  , rkNativeSource = ""
  , rkExpectedStdout = out
  }

-- | A P\/Invoke leaf method.
leafMethod :: String -> String -> String -> CilMethod
leafMethod name lib entry =
  (plainMethod name TVoid [IRet])
    { metPInvoke = Just (CilPInvoke lib entry 0)
    }

-- | The preview\/bundle agreement: the preview bundle half is the
-- one-shot bundle, and the preview text is the newline rendering of
-- the bundle notes, for both success and refusal outcomes.
previewMatches :: RealKernel -> Bool
previewMatches kernel =
  case (emitPreviewB11 kernel, emitRealKernel kernel) of
    (Right (bundle, text), Right bundle2) ->
      bundle == bundle2 && text == unlines (lbNotes bundle)
    (Left err1, Left err2) -> err1 == err2
    (Right _, Left _) -> False
    (Left _, Right _) -> False

-- | Emitter leg: regression (B11 note text and preview agree with
-- the legacy list rendering and the one-shot bundle), positive
-- (leaf and multi-leaf kernels, exact note text), negative (empty
-- app names fail closed, empty oracles stay total).
-- (see Note [Tier11 B3 Emitter Preview]).
legEmitter :: [Check]
legEmitter = regression ++ positive ++ negative
  where
    noPin = mkKernel "NoPin" "42\n"
      [plainMethod "Run" TInt32 [ILdcI4 1, IRet]] []
    progPin = mkKernel "ProgPin" "7\n"
      [ plainMethod "Setup" TVoid [IRet]
      , leafMethod "Leaf" "ffi_helper" "bench_transform"
      ] []
    extraPin = mkKernel "ExtraPin" "7\n"
      [plainMethod "Run" TInt32 [ILdcI4 1, IRet]]
      [ mkType "Helpers" [plainMethod "Help" TVoid [IRet]]
      , mkType "Leaves" [leafMethod "Leaf" "m2" "e2"]
      ]
    regression :: [Check]
    regression =
      [ ("notes-text-agree"
        , all (\k -> bundleNotesTextB11 k (kernelPInvoke k) ""
            == unlines (bundleNotesB9 k (kernelPInvoke k))) [noPin, progPin, extraPin])
      , ("preview-agree"
        , all previewMatches [noPin, progPin, extraPin, mkKernel "" "1\n" [] []])
      , ("preview-empty-app"
        , emitPreviewB11 (mkKernel "" "1\n" [] [])
          == Left "ClrLiveExeEmitter: empty app name")
      , ("pin-prog"
        , kernelPInvoke progPin == Just ("ffi_helper", "bench_transform"))
      ]
    positive :: [Check]
    positive =
      [ ("pin-extra", kernelPInvoke extraPin == Just ("m2", "e2"))
      , ("pin-none", kernelPInvoke noPin == Nothing)
      , ("notes-pinvoke-line"
        , "pinvoke=DllImport(ffi_helper, bench_transform, cdecl)\n" `isInfixOf`
          bundleNotesTextB11 progPin (kernelPInvoke progPin) "")
      , ("notes-no-pinvoke"
        , bundleNotesTextB11 noPin Nothing ""
          == "entry=Bench.Program.Main(string[])->void\noracle=42\noutput=System.Console.WriteLine(int64)\ntiming=System.Diagnostics.Stopwatch.GetTimestamp/get_Frequency\n")
      , ("preview-bundle-app"
        , isRightE (emitPreviewB11 noPin) && case emitPreviewB11 noPin of
            Right (bundle, _text) -> lbApp bundle == "NoPin" && lbPInvoke bundle == Nothing
            Left _err -> False)
      ]
    negative :: [Check]
    negative =
      [ ("empty-app-refused"
        , emitRealKernel (mkKernel "" "1\n" [] [])
          == Left "ClrLiveExeEmitter: empty app name")
      , ("empty-app-pair"
        , emitPreviewB11 (mkKernel "" "x" [] []) == Left "ClrLiveExeEmitter: empty app name"
          && emitPreviewB11 (mkKernel "" "x" [] []) == fmap (\b -> (b, unlines (lbNotes b))) (emitRealKernel (mkKernel "" "x" [] [])))
      , ("notes-empty-oracle-total"
        , bundleNotesTextB11 (mkKernel "M" "" [] []) Nothing ""
          == "entry=Bench.Program.Main(string[])->void\noracle=\noutput=System.Console.WriteLine(int64)\ntiming=System.Diagnostics.Stopwatch.GetTimestamp/get_Frequency\n")
      ]

-- ---------------------------------------------------------------------------
-- Perf JSON leg
-- ---------------------------------------------------------------------------

-- | One synthetic static-metrics row.
mkStatic :: Int -> Int -> Int -> Int -> StaticMetrics
mkStatic cilBytes instrs tailCount vol = StaticMetrics cilBytes instrs tailCount vol 0 0 1 8

-- | One synthetic node census: @con@ constructors, @pureCalls@ pure
-- recursive calls, everything else zero.
mkNodes :: Int -> Int -> NodeCounts
mkNodes con pureCalls = zeroNodes { ncCon = con, ncPureRec = pureCalls }

-- | One synthetic telemetry sample over a real corpus entry module.
mkTele
  :: KernelSpec -> PassLevel -> (Integer, Int) -> StaticMetrics -> NodeCounts
  -> KernelTelemetry
mkTele ks lvl ev sm nc =
  KernelTelemetry lvl (kernelEntry ks) BS.empty ev (fst ev) sm nc

-- | Three real-corpus paired rows (0-pass versus 6-pass).
teleRows :: [(KernelSpec, KernelTelemetry, KernelTelemetry)]
teleRows = zipWith mkRow [0 :: Int ..] (take 3 allKernels)
  where
    mkRow n ks =
      ( ks
      , mkTele ks Opt0 (ksExpected ks, 10 + n) (mkStatic (100 + n) (20 + n) n 1) (mkNodes (3 + n) 1)
      , mkTele ks Opt6 (ksExpected ks, 12 + n) (mkStatic (90 + n) (18 + n) (n + 1) 1) (mkNodes (2 + n) 1)
      )

-- | Escape corpus: empties, controls, high bytes, and a long run.
escapeCorpus :: [String]
escapeCorpus =
  [ ""
  , "abc"
  , "\"\\\n\r\t"
  , "\x01\x1f"
  , "AZaz09 ~"
  , "\x7f\x80"
  , "uni-\x03bb"
  , "a\"b\nc\x01"
  , concat (replicate 200 "xy\"\n")
  ]

-- | Join corpus: empty, singleton, multi-fragment, and a long run.
joinCorpus :: [(String, [String])]
joinCorpus =
  [ (",", [])
  , (",", ["a"])
  , (",", ["a", "b", "c"])
  , ("", ["a", "b"])
  , ("SEP", ["x"])
  , ("|", replicate 100 "z")
  , (",", ["", ""])
  ]

-- | Perf leg: regression (B11 escape, join, census, and streaming
-- agree with the legacy shapes and independent oracles),
-- positive (exact empty-document goldens, real-corpus report
-- content, dotnet stanza), negative (empty inputs stay total).
-- (see Note [Tier11 B3 JSON Builders]).
legPerf :: [Check]
legPerf = regression ++ positive ++ negative
  where
    rowStr r = renderKernelRowB11 r ""
    cellStr (ks, t0, t6, variant) = renderCellB11 (ks, t0, t6, variant) ""
    regression :: [Check]
    regression =
      [ ("escape-agree"
        , all (\s -> jsonEscape s == jsonEscapeB11 s ""
            && jsonEscapeB11 s "" == escapeOracle s) escapeCorpus)
      , ("escape-controls"
        , jsonEscape "\"\\\n\r\t\b\f" == "\"\\\"\\\\\\n\\r\\t\\u0008\\u000c\"")
      , ("join-agree"
        , all (\(sep, frags) -> intercalateB11 sep frags "" == joinOracle sep frags) joinCorpus)
      , ("totals-agree"
        , all (\rows -> totalsB11 rows == totalsOracle rows) [[], take 1 teleRows, teleRows])
      , ("rows-stream-agree"
        , renderKernelRowsB11 teleRows "" == joinOracle "," (map rowStr teleRows))
      , ("cells-stream-agree"
        , renderCellsB11 teleRows ""
          == joinOracle "," (concatMap (\r -> let (ks, t0, t6) = r
                                             in [cellStr (ks, t0, t6, "opt0"), cellStr (ks, t0, t6, "opt6")]) teleRows))
      ]
    positive :: [Check]
    positive =
      [ ("full-empty-golden"
        , renderFullReport "warm" True Nothing []
          == "{\"tool\":\"clr-bench-runner\",\"target\":\"clr-unknown-net10\",\"mstg_version\":\"3.0\",\"execution_mode\":\"warm\",\"simulated\":true,\"dotnet\":null,\"kernels\":[],\"totals\":{\"kernels\":0,\"eval_forces_0\":0,\"eval_forces_6\":0,\"cil_instrs_0\":0,\"cil_instrs_6\":0,\"cil_text_bytes_0\":0,\"cil_text_bytes_6\":0,\"tail_prefixes_6\":0,\"heap_alloc_sites_0\":0,\"heap_alloc_sites_6\":0},\"cells\":[]}")
      , ("preview-empty-golden"
        , renderDashboardPreview "warm" True []
          == "{\"tool\":\"clr-bench-runner\",\"target\":\"clr-unknown-net10\",\"execution_mode\":\"warm\",\"simulated\":true,\"cells\":[]}")
      , ("report-has-kernels"
        , "\"name\":\"fib20\"" `isInfixOf` renderFullReport "warm" True Nothing teleRows
          && "\"variant\":\"opt6\"" `isInfixOf` renderFullReport "warm" True Nothing teleRows
          && "\"runtime\":\"clr_net10\"" `isInfixOf` renderCellsB11 teleRows "")
      , ("dotnet-stanza"
        , "\"path\":\"/dotnet\"" `isInfixOf`
          renderFullReport "warm" True (Just (DotnetInfo "/dotnet" "10.0.100")) teleRows)
      , ("simulated-false"
        , "\"simulated\":false" `isInfixOf` renderFullReport "warm" False Nothing [])
      ]
    negative :: [Check]
    negative =
      [ ("totals-empty-zero"
        , totalsB11 [] == TotalsB11 0 0 0 0 0 0 0 0 0 0
          && renderTotals [] == renderTotalsB11 (totalsB11 []))
      , ("streams-empty-total"
        , renderCellsB11 [] "" == "" && renderKernelRowsB11 [] "" == "")
      , ("escape-del-total"
        , jsonEscapeB11 "\x7f" "" == "\"\x7f\""
          && intercalateB11 "" ["a", "b"] "" == "ab")
      ]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

-- | Expected total assertion count (kept exact: the triad asserts it).
expectedAsserts :: Int
expectedAsserts = 16 + 15 + 18 + 14 + 16 + 12 + 14

-- | Run the seven triad legs and check the exact tally.
runTally :: IO ()
runTally = do
  (a1, f1) <- runLeg "mb-clr-tier11-b3-daemon" legDaemon
  (a2, f2) <- runLeg "mb-clr-tier11-b3-target" legTarget
  (a3, f3) <- runLeg "mb-clr-tier11-b3-driver-args" legDriverArgs
  (a4, f4) <- runLeg "mb-clr-tier11-b3-driver-render" legDriverRender
  (a5, f5) <- runLeg "mb-clr-tier11-b3-ilc" legIlc
  (a6, f6) <- runLeg "mb-clr-tier11-b3-emitter" legEmitter
  (a7, f7) <- runLeg "mb-clr-tier11-b3-perf" legPerf
  let total = a1 + a2 + a3 + a4 + a5 + a6 + a7
      failed = f1 + f2 + f3 + f4 + f5 + f6 + f7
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
      putStrLn ("usage: mb-clr-tier11-b3-check: " ++ show _other)
      exitFailure
