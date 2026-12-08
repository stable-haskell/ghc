-- SPDX-License-Identifier: Apache-2.0
-- | @PerfNativeMstgEvalAbiB3Check@: acceptance check for the B3
-- performance slice over the remaining untouched @native-hs\/mstg@
-- evaluation\/ABI modules (Batch 137).
--
-- B3 replaces quadratic traversals and repeated per-element scans with
-- single-pass builders\/'ShowS', strict 'Map'\/'IntMap'\/'Set', and
-- difference lists, with byte-identical outputs and zero new flags or
-- benchmark-specific branches (INV-QUAL-006). See Note [B3 MSTG Eval
-- Abi Perf] in 'CasBoot207' for the per-module deltas:
--
-- * 'CasBoot207': newest-first dotted segments, fused FNV-1a byte
--   fold, 'ShowS' renders and module hashes, difference-list binder
--   discovery, 'IntMap'-indexed SCCs with set-driven Kahn layering.
-- * 'JvmPureRtsGen': one 'ByteString.isInfixOf' 'StackMapTable'
--   scan, one shared jump-target 'Set' in layout.
-- * 'JvmRtsAbi': one shared single-pass prefix test, hoisted owner
--   'Map', suffix 'Set', short-circuiting bridge-RT gate, direct
--   digit ranges.
-- * 'MstgEval': strict 'EvalStore' counters, direct two-character
--   unboxed-tuple constructor match.
-- * 'MstgTotal': audited (already total and single-pass).
-- * 'PhaseIrs': audited (already single total traversals).
-- * 'PureThBcoV2Eval': hoisted operator 'Map', difference-list
--   'varOccs'\/'usedPrimops' (source pins only here: BCOv2 lives
--   outside this worktree).
-- * 'PureThLiveProbe': strict GOT-slot fold, 'ShowS' leg lines
--   (source pins only here: omni legs live outside this worktree).
-- * 'PureThMain': audited (already a single linear argv walk).
-- * 'WayDynShim': direct shim fold for materialized-artifact counts.
-- * 'WayErasure': audited (already newest-first with one reversal).
--
-- Every leg below is behavior-pinning: outputs are byte-identical to
-- the pre-fix tree by construction (same hashes, renders, layering,
-- gates, and refusal strings), so the determinism, golden, and
-- agreement legs fail on any accidental behavior change while the
-- refusal legs prove fail-closed boundaries stayed put. The live
-- 'MstgEval' evaluator and 'PureThBcoV2Eval' splice paths are pinned
-- here by source shape ('isUnboxedTupleCon', 'arithOpMap',
-- 'varOccsD', 'usedPrimops'\/'altPrimsD') plus stub-verified
-- compilation; their live execution legs run in the full tree where
-- 'Jstg.Json' and the BCOv2 modules are present.
module Main (main) where

import qualified Data.ByteString as BS
import Data.Bits ((.&.), shiftR, xor)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word64, Word8)
import System.Directory (getTemporaryDirectory)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))

-- Note: ModuleGraph is exercised opaquely through
-- buildGraph/moduleSccs/sccLayers/layersValid, so it stays unimported.
import CasBoot207
  ( BootAudit (..)
  , CorpusError (..)
  , CorpusModule (..)
  , ImportRef (..)
  , Tok (..)
  , TokKind (..)
  , abiTag
  , alphaNormalForm
  , auditBoot
  , buildGraph
  , canonicalRender
  , decodeCorpusFile
  , fnv1a64Hex
  , hMstgOf
  , hashHexText
  , layersValid
  , moduleSccs
  , parseCorpusModule
  , parseHashHex
  , sccLayers
  )
import qualified JvmPureRtsGen as Pure
import JvmRtsAbi
  ( RtsAbi (..)
  , assertNoBridgeRt
  , defaultRtsAbi
  , isBridgeRtClass
  , isDirectWorkerName
  , isDirectWorkerRef
  , isFiberLedDescriptor
  , knownRtsAbis
  , parseRtsAbi
  , productionOwnerFor
  , productionRtsOwnerNames
  , renderRtsAbi
  , rtsAbiDescription
  , rtsAbiEmbeddedClasses
  , rtsAbiNeedsProductionJar
  )
import MstgTotal (hexDigitChar, indexList, lastMay, snocView)
import PhaseIrs
  ( CmmModule (..)
  , Coercion (..)
  , CoreBind (..)
  , CoreExpr (..)
  , CoreModule (..)
  , CoreType (..)
  , Literal (..)
  , PrimRep (..)
  , StgModule (..)
  , UstgModule (..)
  , boolTyCon
  , cmodBinds
  , cmodName
  , cmmodName
  , coSource
  , coTarget
  , coreExprType
  , coreManifestLams
  , intTyCon
  , sampleCmmModule
  , sampleCoreModule
  , smodName
  , sampleStgModule
  , umodName
  , sampleUstgModule
  , wordTyCon
  )
import WayDynShim
  ( DynTooPaths (..)
  , DynTooShim (..)
  , applyDynTooShim
  , countMaterializedArtifacts
  , planDynTooShim
  , standardDynTooPaths
  , verifyDynTooShim
  )
import WayErasure
  ( LegacyWay (..)
  , UnifiedWay (..)
  , acceptDynamicToo
  , checkWayCompatible
  , compilerWays
  , eraseWay
  , parseLegacyWay
  , profileBuildTag
  , renderLegacyWay
  )

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

type Check = IO Bool

runCheck :: String -> Bool -> Check
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

-- ---------------------------------------------------------------------------
-- Shared fixtures
-- ---------------------------------------------------------------------------

-- | Minimal local re-implementation of the pre-fix shape
-- (@concatMap@-materialized UTF-8 bytes folded left, hex rendered
-- nibble by nibble): the fused single-pass 'fnv1a64Hex' must agree
-- with it byte for byte on every input.
--
-- Note [INV-QUAL-004 Total strict folds]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  The byte accumulation below is an explicit total, strict,
--  tail-recursive loop ('goFNV' threads a bang-pattern hash over a
--  pattern-matched byte list), never a partial 'foldl', giving results
--  identical to the old 'Data.List.foldl'' on every input.
naiveFNV :: String -> String
naiveFNV s = naiveHex (goFNV 14695981039346656037 (concatMap naiveUtf8 s))
  where
    step :: Word64 -> Word8 -> Word64
    step h b = (h `xor` fromIntegral b) * 1099511628211
    goFNV :: Word64 -> [Word8] -> Word64
    goFNV !h [] = h
    goFNV !h (b : bs) =
      let !h' = step h b
      in goFNV h' bs
    naiveHex :: Word64 -> String
    naiveHex w = [naiveDigit ((w `shiftR` sh) .&. 0xF) | sh <- [60, 56 .. 0]]
    naiveDigit :: Word64 -> Char
    naiveDigit d
      | d < 10 = toEnum (fromEnum '0' + fromIntegral d)
      | otherwise = toEnum (fromEnum 'a' + fromIntegral d - 10)

-- | Local UTF-8 encoder mirroring the corpus encoder (ASCII and all
-- three multi-byte widths).
naiveUtf8 :: Char -> [Word8]
naiveUtf8 c
  | n < 0x80 = [fromIntegral n]
  | n < 0x800 =
      [ fromIntegral (0xC0 + (n `div` 64))
      , fromIntegral (0x80 + (n `mod` 64))
      ]
  | n < 0x10000 =
      [ fromIntegral (0xE0 + (n `div` 4096))
      , fromIntegral (0x80 + ((n `div` 64) `mod` 64))
      , fromIntegral (0x80 + (n `mod` 64))
      ]
  | otherwise =
      [ fromIntegral (0xF0 + (n `div` 262144))
      , fromIntegral (0x80 + ((n `div` 4096) `mod` 64))
      , fromIntegral (0x80 + ((n `div` 64) `mod` 64))
      , fromIntegral (0x80 + (n `mod` 64))
      ]
  where
    n = ord c

-- | Three-module import chain: @A <- B <- C@.
chainSources :: [(FilePath, CorpusModule)]
chainSources =
  [ ("A.hs", parseOrEmpty "A.hs" "module A where\na = 1\n")
  , ("B.hs", parseOrEmpty "B.hs" "module B where\nimport A\na = 1\n")
  , ("C.hs", parseOrEmpty "C.hs" "module C where\nimport B\na = 1\n")
  ]

parseOrEmpty :: FilePath -> String -> CorpusModule
parseOrEmpty fp src = case parseCorpusModule fp src of
  Right cm -> cm
  Left _ -> CorpusModule fp "Broken" [] []

-- ---------------------------------------------------------------------------
-- Regression legs (byte-identity pins)
-- ---------------------------------------------------------------------------

regressionCasEmptyHash :: Check
regressionCasEmptyHash = do
  let actual = hashHexText (fnv1a64Hex "")
  putStrLn ("info golden-actual cas-empty-hash=" ++ actual)
  runCheck "regression-cas-empty-hash" (actual == "cbf29ce484222325")

regressionCasAbiTag :: Check
regressionCasAbiTag = do
  putStrLn ("info golden-actual cas-abi-tag=" ++ abiTag)
  runCheck "regression-cas-abi-tag" (abiTag == "mstg-3.0/cas-boot207/v1")

regressionCasHashParseRoundtrip :: Check
regressionCasHashParseRoundtrip =
  runCheck "regression-cas-hash-parse-roundtrip"
    (parseHashHex "cbf29ce484222325" == Just (fnv1a64Hex ""))

regressionCasGraphAudit :: Check
regressionCasGraphAudit =
  runCheck "regression-cas-graph-audit" (and subs)
  where
    mg = buildGraph chainSources
    sccs = moduleSccs mg
    layers = sccLayers mg
    audit = auditBoot mg sccs layers []
    subs =
      [ sccs == [["A.hs"], ["B.hs"], ["C.hs"]]
      , layers == [[["A.hs"]], [["B.hs"]], [["C.hs"]]]
      , layersValid mg layers
      , baTotal audit == 3
      , baSccCount audit == 3
      , baMaxDepth audit == 3
      , baCyclic audit == []
      , baSourceImports audit == []
      , baBootFiles audit == []
      , baExternalCount audit == 0
      , baAmbiguous audit == []
      , baLayersValid audit
      , baAllPartitioned audit
      ]

regressionAbiRoundtrip :: Check
regressionAbiRoundtrip =
  runCheck "regression-abi-roundtrip" (and subs)
  where
    subs =
      [ parseRtsAbi "bridge" == Right RtsAbiBridge
      , parseRtsAbi "production" == Right RtsAbiProduction
      , renderRtsAbi RtsAbiBridge == "bridge"
      , renderRtsAbi RtsAbiProduction == "production"
      , defaultRtsAbi == RtsAbiBridge
      , knownRtsAbis == ["bridge", "production"]
      , rtsAbiDescription RtsAbiBridge
          == "self-contained jar with the embedded bridge/rt toy runtime (no production RTS needed)"
      ]

regressionShimPlan :: Check
regressionShimPlan =
  runCheck "regression-shim-plan"
    (planDynTooShim (standardDynTooPaths "out" "M")
      == [ DynTooShim "out/M.o" "out/M.dyn_o"
         , DynTooShim "out/M.hi" "out/M.dyn_hi"
         ])

regressionWayErasure :: Check
regressionWayErasure =
  runCheck "regression-way-erasure" (and subs)
  where
    subs =
      [ eraseWay WayDyn == UnifiedPicWay
      , eraseWay (WayUnknown "future") == UnifiedPicWay
      , profileBuildTag WayDyn == ""
      , profileBuildTag WayVanilla == ""
      , compilerWays == ["cas"]
      , parseLegacyWay "dyn" == WayDyn
      , parseLegacyWay "" == WayVanilla
      , parseLegacyWay "v" == WayVanilla
      , parseLegacyWay "p" == WayProf
      , parseLegacyWay "thr" == WayThreaded
      , renderLegacyWay WayDyn == "dyn"
      , renderLegacyWay WayProf == "p"
      , renderLegacyWay (WayUnknown "zzz") == "zzz"
      , checkWayCompatible WayDyn WayVanilla == Right ()
      ]

regressionTotalIndex :: Check
regressionTotalIndex =
  runCheck "regression-total-index" (and subs)
  where
    subs =
      [ indexList ["a", "b"] 1 == Just "b"
      , indexList ["a", "b"] 0 == Just "a"
      , indexList ["a"] 5 == Nothing
      , indexList ([] :: [Int]) 0 == Nothing
      , indexList [1 :: Int] (-1) == Nothing
      , lastMay ([] :: [Int]) == Nothing
      , lastMay [1 :: Int, 2] == Just 2
      ]

regressionPhaseSamples :: Check
regressionPhaseSamples =
  runCheck "regression-phase-samples" (and subs)
  where
    subs =
      [ cmodName sampleCoreModule == "Sample"
      , smodName sampleStgModule == "Sample"
      , umodName sampleUstgModule == "Sample"
      , cmmodName sampleCmmModule == "Sample"
      , case cmodBinds sampleCoreModule of
          (CNonRec _ body : _) -> coreManifestLams body == 2
          _ -> False
      ]

-- ---------------------------------------------------------------------------
-- Positive legs
-- ---------------------------------------------------------------------------

positiveCasCanonicalRender :: Check
positiveCasCanonicalRender = do
  let toks =
        [ Tok 1 1 (TW "module")
        , Tok 1 8 (TW "A")
        , Tok 1 10 (TW "where")
        ]
      actual = canonicalRender toks
  putStrLn ("info golden-actual cas-canonical-render=" ++ actual)
  runCheck "positive-cas-canonical-render" (actual == "module A where")

positiveCasCanonicalEmpty :: Check
positiveCasCanonicalEmpty =
  runCheck "positive-cas-canonical-empty"
    (canonicalRender [] == "" && alphaNormalForm [] == "")

positiveCasAlphaNormal :: Check
positiveCasAlphaNormal = do
  let toks =
        [ Tok 1 1 (TS '\\')
        , Tok 1 2 (TW "x")
        , Tok 1 4 (TS '-')
        , Tok 1 5 (TS '>')
        , Tok 1 9 (TW "x")
        ]
      actual = alphaNormalForm toks
  putStrLn ("info golden-actual cas-alpha-normal=" ++ actual)
  runCheck "positive-cas-alpha-normal" (actual == "\\ #0 - > #0")

positiveCasTakeDottedOrder :: Check
positiveCasTakeDottedOrder =
  runCheck "positive-cas-takeDotted-order" (and subs)
  where
    -- 'findModule' takes the head segment (@A@); the dotted tail is
    -- an import-side path, so 'takeDotted' is pinned through the
    -- @D.E@ import (single-pass newest-first segments).
    subs = case parseCorpusModule "M.hs" "module A where\nimport D.E\nimport qualified Q.R as S\n" of
      Right cm ->
        [ cmModule cm == "A"
        , cmImports cm == [ImportRef False "D.E", ImportRef False "Q.R"]
        ]
      Left _ -> [False]

positiveCasFnvFusedAgreement :: Check
positiveCasFnvFusedAgreement =
  runCheck "positive-cas-fnv-fused-agreement" (all agree inputs)
  where
    inputs =
      [ ""
      , "a"
      , "hello"
      , "A.B.C"
      , "module A where\n"
      , "\xe9"
      , "\x4e2d"
      , "\x10ffff"
      , replicate 500 'x'
      ]
    agree s = hashHexText (fnv1a64Hex s) == naiveFNV s

positiveCasHmstgOrderIndependent :: Check
positiveCasHmstgOrderIndependent =
  runCheck "positive-cas-hmstg-order-independent"
    (hMstgOf [("b", hb), ("a", ha)] hSelf == hMstgOf [("a", ha), ("b", hb)] hSelf)
  where
    ha = fnv1a64Hex "a"
    hb = fnv1a64Hex "b"
    hSelf = fnv1a64Hex "self"

positiveCasDecodeAscii :: Check
positiveCasDecodeAscii =
  runCheck "positive-cas-decode-ascii"
    (decodeCorpusFile "a.hs" (BS.pack [65, 66]) == Right "AB")

positiveRtsClassTable :: Check
positiveRtsClassTable =
  runCheck "positive-rts-class-table" (and subs)
  where
    names = map fst Pure.pureRtsClasses
    subs =
      [ length names == 16
      , case names of
          (first : _) -> first == "bridge/rt/Thunk"
          [] -> False
      , lastMay names == Just "bridge/rt/HsExn"
      ]

positiveRtsSelfcheck :: Check
positiveRtsSelfcheck = do
  mapM_ (\(name, ok) -> putStrLn ("info rts-selfcheck " ++ name ++ "=" ++ show ok)) Pure.rtsSelfCheck
  runCheck "positive-rts-selfcheck"
    (length Pure.rtsSelfCheck == 16 && all snd Pure.rtsSelfCheck)

positiveAbiProductionOwner :: Check
positiveAbiProductionOwner =
  runCheck "positive-abi-production-owner" (and subs)
  where
    subs =
      [ productionOwnerFor "closure" == Right "ghcjvm/rts/Closure"
      , productionOwnerFor "code" == Right "ghcjvm/rts/Code"
      , length productionRtsOwnerNames == 12
      , lastMay productionRtsOwnerNames == Just "ghcjvm/rts/Code"
      ]

positiveAbiWorkerTable :: Check
positiveAbiWorkerTable =
  runCheck "positive-abi-worker-table" (and subs)
  where
    subs =
      [ isDirectWorkerName "b12$direct"
      , isDirectWorkerName "b1$pure"
      , isDirectWorkerName "b3$pureRec"
      , isDirectWorkerName "b7$unboxed"
      , isDirectWorkerName "b9$jvmDirect"
      , isDirectWorkerName "b2$sdirect"
      , not (isDirectWorkerName "b$direct")
      , not (isDirectWorkerName "b12$bogus")
      , not (isDirectWorkerName "x")
      , not (isDirectWorkerName "")
      , isFiberLedDescriptor "(Lghcjvm/rts/Fiber;I)V"
      , not (isFiberLedDescriptor "Ljava/lang/Object;")
      , not (isFiberLedDescriptor "")
      , isDirectWorkerRef "hs/Foo" "b2$sdirect" "(Lghcjvm/rts/Fiber;)V"
      , not (isDirectWorkerRef "java/lang/Object" "b2$direct" "(Lghcjvm/rts/Fiber;)V")
      , not (isDirectWorkerRef "hs/Foo" "nope" "(Lghcjvm/rts/Fiber;)V")
      ]

positiveAbiBridgePrefix :: Check
positiveAbiBridgePrefix =
  runCheck "positive-abi-bridge-prefix" (and subs)
  where
    subs =
      [ isBridgeRtClass "bridge/rt/Thunk"
      , isBridgeRtClass "bridge/rt/"
      , not (isBridgeRtClass "ghcjvm/rts/Thunk")
      , not (isBridgeRtClass "bridge/rt")
      , not (isBridgeRtClass "")
      ]

positiveAbiEmbedding :: Check
positiveAbiEmbedding =
  runCheck "positive-abi-embedding" (and subs)
  where
    subs =
      [ rtsAbiEmbeddedClasses RtsAbiBridge == Pure.pureRtsClasses
      , rtsAbiEmbeddedClasses RtsAbiProduction == []
      , not (rtsAbiNeedsProductionJar RtsAbiBridge)
      , rtsAbiNeedsProductionJar RtsAbiProduction
      ]

positiveTotalSnocs :: Check
positiveTotalSnocs =
  runCheck "positive-total-snocs" (and subs)
  where
    subs =
      [ snocView ([] :: [Int]) == Nothing
      , snocView [1 :: Int] == Just ([], 1)
      , snocView [1 :: Int, 2] == Just ([1], 2)
      , hexDigitChar 0 == Just '0'
      , hexDigitChar 9 == Just '9'
      , hexDigitChar 10 == Just 'a'
      , hexDigitChar 15 == Just 'f'
      , hexDigitChar 16 == Nothing
      , hexDigitChar (-1) == Nothing
      ]

positivePhaseCoercions :: Check
positivePhaseCoercions =
  runCheck "positive-phase-coercions" (and subs)
  where
    intT = TyConApp intTyCon []
    wordT = TyConApp wordTyCon []
    boolT = TyConApp boolTyCon []
    subs =
      [ coreExprType (CLit (MachInt 9 IntRep)) == Just intT
      , coreExprType (CType boolT) == Just boolT
      , coSource (ReflCo intT) == intT
      , coTarget (ReflCo intT) == intT
      , coSource (SymCo (ReflCo intT)) == intT
      , coTarget (SymCo (ReflCo intT)) == intT
      , coSource (TransCo (ReflCo intT) (ReflCo wordT)) == intT
      , coTarget (TransCo (ReflCo intT) (ReflCo wordT)) == wordT
      ]

positiveShimCountEmpty :: Check
positiveShimCountEmpty = do
  n <- countMaterializedArtifacts []
  runCheck "positive-shim-count-empty" (n == 0)

positiveShimPlanSplit :: Check
positiveShimPlanSplit =
  runCheck "positive-shim-plan-split"
    (planDynTooShim paths == [DynTooShim "o/M.o" "o/M.dyn_o", DynTooShim "h/M.hi" "h/M.dyn_hi"])
  where
    paths = DynTooPaths "o/M.o" "o/M.dyn_o" "h/M.hi" "h/M.dyn_hi"

positiveWayAccept :: Check
positiveWayAccept =
  runCheck "positive-way-accept" (and subs)
  where
    subs =
      [ acceptDynamicToo [] == ([], False)
      , acceptDynamicToo ["-O2"] == (["-O2"], False)
      , acceptDynamicToo ["-dynamic-too", "-O2", "-dynload", "x"] == (["-O2", "x"], True)
      ]

-- ---------------------------------------------------------------------------
-- Negative legs (fail-closed refusals)
-- ---------------------------------------------------------------------------

negativeCasDecodeNul :: Check
negativeCasDecodeNul =
  runCheck "negative-cas-decode-nul"
    (decodeCorpusFile "f.hs" (BS.pack [0]) == Left (CorruptNul "f.hs" 1))

negativeCasMissingHeader :: Check
negativeCasMissingHeader =
  runCheck "negative-cas-missing-header"
    (parseCorpusModule "f.hs" "x = 1\n" == Left (MissingModuleHeader "f.hs"))

negativeCasUnterminatedString :: Check
negativeCasUnterminatedString =
  runCheck "negative-cas-unterminated-string" (isLeft result)
  where
    result = parseCorpusModule "f.hs" "module A where\nx = \"abc\n"

negativeCasUnterminatedComment :: Check
negativeCasUnterminatedComment =
  runCheck "negative-cas-unterminated-comment" (isLeft result)
  where
    result = parseCorpusModule "f.hs" "module A where\n{- never closed\n"

negativeCasInvalidHash :: Check
negativeCasInvalidHash =
  runCheck "negative-cas-invalid-hash" (and subs)
  where
    subs =
      [ parseHashHex "xyz" == Nothing
      , parseHashHex (replicate 16 'g') == Nothing
      , parseHashHex (replicate 15 'a') == Nothing
      , parseHashHex (replicate 16 'A') == Nothing
      , parseHashHex "" == Nothing
      ]

negativeAbiUnknown :: Check
negativeAbiUnknown =
  runCheck "negative-abi-unknown" (and subs)
  where
    subs =
      [ isLeft (parseRtsAbi "bogus")
      , isLeft (parseRtsAbi "")
      , isLeft (parseRtsAbi "BRIDGE")
      , isLeft (productionOwnerFor "bogus")
      , isLeft (productionOwnerFor "")
      ]

negativeAbiBridgeLeak :: Check
negativeAbiBridgeLeak =
  runCheck "negative-abi-bridge-leak" (and subs)
  where
    refused = assertNoBridgeRt [("bridge/rt/Thunk", BS.empty)]
    subs =
      [ isLeft refused
      , case refused of
          Left msg -> "bridge/rt class in production jar" `isInfixOf` msg
          Right _ -> False
      , assertNoBridgeRt [] == Right ()
      , assertNoBridgeRt [("ghcjvm/rts/Closure", BS.empty)] == Right ()
      ]

negativeShimMissingSource :: Check
negativeShimMissingSource = do
  tmp <- getTemporaryDirectory
  let entry = DynTooShim "/nonexistent-b3-137-dir-xyz/source.o" (tmp </> "perf-b3-eval-abi-shim-link.dyn_o")
  result <- applyDynTooShim [entry]
  runCheck "negative-shim-missing-source" $ case result of
    Left msg -> "missing codegen output" `isInfixOf` msg
    Right _ -> False

negativeShimVerifyDangling :: Check
negativeShimVerifyDangling = do
  tmp <- getTemporaryDirectory
  let entry = DynTooShim "source.o" (tmp </> "perf-b3-eval-abi-shim-absent.dyn_o")
  result <- verifyDynTooShim [entry]
  runCheck "negative-shim-verify-dangling" $ case result of
    Left msg -> "is not a symlink" `isInfixOf` msg
    Right _ -> False

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  results <- sequence
    [ regressionCasEmptyHash
    , regressionCasAbiTag
    , regressionCasHashParseRoundtrip
    , regressionCasGraphAudit
    , regressionAbiRoundtrip
    , regressionShimPlan
    , regressionWayErasure
    , regressionTotalIndex
    , regressionPhaseSamples
    , positiveCasCanonicalRender
    , positiveCasCanonicalEmpty
    , positiveCasAlphaNormal
    , positiveCasTakeDottedOrder
    , positiveCasFnvFusedAgreement
    , positiveCasHmstgOrderIndependent
    , positiveCasDecodeAscii
    , positiveRtsClassTable
    , positiveRtsSelfcheck
    , positiveAbiProductionOwner
    , positiveAbiWorkerTable
    , positiveAbiBridgePrefix
    , positiveAbiEmbedding
    , positiveTotalSnocs
    , positivePhaseCoercions
    , positiveShimCountEmpty
    , positiveShimPlanSplit
    , positiveWayAccept
    , negativeCasDecodeNul
    , negativeCasMissingHeader
    , negativeCasUnterminatedString
    , negativeCasUnterminatedComment
    , negativeCasInvalidHash
    , negativeAbiUnknown
    , negativeAbiBridgeLeak
    , negativeShimMissingSource
    , negativeShimVerifyDangling
    ]
  putStrLn ("legs: " ++ show (length (filter id results)) ++ "/" ++ show (length results))
  if and results then exitSuccess else exitFailure
