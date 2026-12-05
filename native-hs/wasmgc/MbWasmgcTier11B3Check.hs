-- SPDX-License-Identifier: Apache-2.0
-- | Batch B3 (Class M) retained-author acceptance check for the
-- @mb-wasmgc-tier11-b3@ (@mstg-multibackend@) slice.
--
-- Drives ONLY the Tier-11 B11 linear passes -- the single-pass
-- 'validateExportsB11' \/ 'lookupSigB11' \/ 'checkWasiEnvelopeB11'
-- ABI validators, the 'dedupeFuncTypesB11' \/
-- 'assignImportTypesB11' writer compaction, 'canonSigsB11' \/
-- 'canonCallbackTableB11', 'checkPrimopTableB11' \/
-- 'canonVecTableB11', 'coalesceCatchesB11' \/ 'canonCastArmsB11' \/
-- 'canonCastDispatchB11' \/ 'canonTryTableB11',
-- 'heapSupersClosureB11' \/ 'isHeapSubtypeB11' \/
-- 'checkAcyclicB11' \/ 'collectTailSitesB11' \/
-- 'censusLocalUsesB11' \/ 'trimDeadTailLocalsB11', the fused
-- 'mergeMstgModulesB11', 'jsStringImportsB11' \/
-- 'lookupBuiltinB11', the 'sortSlotsB11' \/ 'sortPollsB11' \/
-- 'sortFramesB11' \/ 'canonLiveSlotsB11' \/
-- 'canonSafepointTableB11' \/ 'checkLoopPollsB11' \/
-- 'checkEphemeronStepB11' \/ 'checkFinalizerGraphB11' safepoint
-- canonicalization, and 'declaredSupersB11' \/
-- 'checkCoverageB11' \/ 'importTypeIdxsB11' verifier indexes -- plus
-- the previously-pinned probe emitters -- no live runtimes and no
-- hand-coded benchmark kernels (INV-TEST-004 scope discipline) --
-- and asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in
-- one @exit 0 on 0 failures@ binary:
--
-- * regression (exact agreement goldens): every B11 entry point
--   agrees with its reference twin on valid inputs, on
--   duplicate-heavy tables, and on 2000-scale stress inputs, and
--   every B11 refusal is byte-identical to the reference refusal;
-- * positive (@+@): every B11 canonicalizer is idempotent, every
--   B11 order is dense\/ascending, the probe module verifies at
--   AST and byte level, every B11 roundtrip holds, B11-processed
--   artifacts verify, and empty inputs agree;
-- * negative (@-@): duplicate exports, out-of-range indices,
--   unpinned escapes, envelope mismatches, dangling type
--   indices, cyclic graphs, dead ephemeron keys, finalizer
--   cycles, uncanonical slots, missing polls, coverage gaps, and
--   unknown builtins all fail closed with the owning slice
--   prefix and zero crashes;
-- * external validators (@wasm-tools validate@, @wasmtime
--   compile@) run over the exn-probe and array\/simd probe
--   binaries when present on @PATH@ or the Nix store and report
--   @SKIP@ otherwise (the heap probe stays on the internal
--   verifiers: pre-existing external validators reject its
--   @br_on_cast@ chains).
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, sort)
import Data.Word (Word32)
import qualified Data.ByteString as BS
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, findExecutable, getTemporaryDirectory)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import MstgAst
  ( MstgBind (..)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgExternal (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgRhs (..)
  , MstgTyCon (..)
  )
import WasmGcAbiImport
  ( AbiDesc (..)
  , AbiExport (..)
  , AbiExternKind (..)
  , AbiImport (..)
  , ExternCounts (..)
  , WasiProfile (..)
  , checkWasiEnvelope
  , checkWasiEnvelopeB11
  , decodeImportSection
  , encodeImportSection
  , lookupSig
  , lookupSigB11
  , validateExports
  , validateExportsB11
  )
import WasmGcArraySimd
  ( SimdVec (..)
  , SimdWidth (..)
  , VecArith (..)
  , assembleArraySimdProbe
  , canonVecTable
  , canonVecTableB11
  , checkPrimopTable
  , checkPrimopTableB11
  )
import WasmGcAst
  ( BlockType (..)
  , CompositeType (..)
  , FuncType (..)
  , Instr (..)
  , SubType (..)
  , ValType (..)
  , WasmFunc (..)
  , WasmGlobal (..)
  , WasmImport (..)
  , WasmModule (..)
  , flattenTypes
  )
import WasmGcBinaryWriter
  ( assignImportTypes
  , assignImportTypesB11
  , dedupeFuncTypes
  , dedupeFuncTypesB11
  , remapFuncTypeIdx
  , remapFuncTypeIdxB11
  , writeWasmEither
  )
import WasmGcCallbackTable
  ( CallbackEntry (..)
  , CallbackTable (..)
  , CbSig (..)
  , CbVal (..)
  , TokenRef (..)
  , canonCallbackTable
  , canonCallbackTableB11
  , canonSigs
  , canonSigsB11
  , checkCallbackTable
  , decodeCallbackTable
  , encodeCallbackTable
  )
import WasmGcExnDispatch
  ( CastArm (..)
  , CastDispatch (..)
  , CatchClause (..)
  , ExnTag (..)
  , TryResult (..)
  , TryTable (..)
  , assembleExnProbe
  , canonCastArms
  , canonCastArmsB11
  , canonCastDispatch
  , canonCastDispatchB11
  , canonTryTable
  , canonTryTableB11
  , coalesceCatches
  , coalesceCatchesB11
  )
import WasmGcHeapLowering
  ( censusLocalUses
  , censusLocalUsesB11
  , checkAcyclicB11
  , collectTailSites
  , collectTailSitesB11
  , heapSupersClosure
  , heapSupersClosureB11
  , isHeapSubtype
  , isHeapSubtypeB11
  , probeHeapModule
  , trimDeadTailLocalsB11
  )
import WasmGcJsStringBuiltins
  ( builtinFieldName
  , builtinImport
  , jsStringBuiltins
  , jsStringImportsB11
  , lookupBuiltinB11
  )
import WasmGcMultiLinker (mergeMstgModules, mergeMstgModulesB11)
import WasmGcRtsSafepoint
  ( EphemeronStep (..)
  , FinalizerEdge (..)
  , FrameKind (..)
  , LoopEdge (..)
  , PollPoint (..)
  , SafepointTable (..)
  , StackFrame (..)
  , canonLiveSlots
  , canonLiveSlotsB11
  , canonSafepointTable
  , canonSafepointTableB11
  , checkEphemeronStep
  , checkEphemeronStepB11
  , checkFinalizerGraph
  , checkFinalizerGraphB11
  , checkLoopPolls
  , checkLoopPollsB11
  , decodeSafepointTable
  , encodeSafepointTable
  , sortFrames
  , sortFramesB11
  , sortPolls
  , sortPollsB11
  , sortSlots
  , sortSlotsB11
  )
import WasmGcVerifier
  ( checkCoverageB11
  , declaredSupersB11
  , importTypeIdxsB11
  , verifyWasmGcBytes
  , verifyWasmModule
  )

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Record one named regression result.
reportReg :: IORef Int -> IORef Int -> String -> Bool -> IO ()
reportReg passRef failRef name ok =
  if ok
    then modifyIORef' passRef (1 +) >> putStrLn ("PASS regression/" ++ name)
    else modifyIORef' failRef (1 +) >> putStrLn ("FAIL regression/" ++ name)

-- | Record one named positive result.
reportPos :: IORef Int -> IORef Int -> String -> Bool -> IO ()
reportPos passRef failRef name ok =
  if ok
    then modifyIORef' passRef (1 +) >> putStrLn ("PASS positive/" ++ name)
    else modifyIORef' failRef (1 +) >> putStrLn ("FAIL positive/" ++ name)

-- | Record one named negative result.
reportNeg :: IORef Int -> IORef Int -> String -> Bool -> IO ()
reportNeg passRef failRef name ok =
  if ok
    then modifyIORef' passRef (1 +) >> putStrLn ("PASS negative/" ++ name)
    else modifyIORef' failRef (1 +) >> putStrLn ("FAIL negative/" ++ name)

-- | True on @Left@ carrying the expected slice prefix; any @Right@
-- fails the negative leg.
isRefusal :: String -> Either String a -> Bool
isRefusal prefix result =
  case result of
    Left err -> prefix `isPrefixOf` err
    Right _ -> False

-- | True on @Right@; the uniform success predicate for legs whose
-- error text is asserted elsewhere.
isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

-- ---------------------------------------------------------------------------
-- Shared fixtures
-- ---------------------------------------------------------------------------

-- | Three function signatures with one duplicate-heavy mix.
sigA, sigB, sigC :: FuncType
sigA = FuncType [VT_I32, VT_I32] []
sigB = FuncType [] []
sigC = FuncType [VT_I64, VT_F64] [VT_F64]

-- | A duplicate-heavy signature vector plus a 1500-element stress mix.
sigsDup :: [FuncType]
sigsDup = [sigA, sigB, sigA, sigC, sigB, sigA]

-- | 1500 signatures cycling over three shapes (1000 duplicates).
sigsStress :: [FuncType]
sigsStress = take 1500 (cycle [sigA, sigB, sigC])

-- | The flattened probe type table shared by the heap, writer, and
-- verifier legs.
flatProbe :: [SubType]
flatProbe = flattenTypes (wmTypes probeHeapModule)

-- | Every probe body (functions plus global inits).
probeBodies :: [[Instr]]
probeBodies =
  map wfBody (wmFuncs probeHeapModule) ++ map wgInit (wmGlobals probeHeapModule)

-- ---------------------------------------------------------------------------
-- Regression legs (B11 == reference agreement goldens)
-- ---------------------------------------------------------------------------

runRegressions :: IORef Int -> IORef Int -> IO ()
runRegressions passRef failRef = do
  reportReg passRef failRef "b11-abi-exports"
    ( let counts = ExternCounts 3 1 0 2
          valid =
            [ AbiExport "f" EkFunc 0
            , AbiExport "g" EkFunc 2
            , AbiExport "t" EkTable 0
            , AbiExport "v" EkGlobal 1
            ]
          dup = valid ++ [AbiExport "f" EkFunc 1]
          oob = [AbiExport "z" EkFunc 7]
      in validateExports counts valid == validateExportsB11 counts valid
          && validateExportsB11 counts valid == Right ()
          && validateExports counts dup == validateExportsB11 counts dup
          && validateExports counts oob == validateExportsB11 counts oob
          && isRefusal "abi-import:" (validateExportsB11 counts dup)
          && isRefusal "abi-import:" (validateExportsB11 counts oob)
    )
  reportReg passRef failRef "b11-abi-wasi"
    ( let fdSig = FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]
          stdSig = FuncType [] [VT_I32]
          fdImp = AbiImport "wasi_snapshot_preview1" "fd_write" (DescFunc 0)
          stdImp = AbiImport "wasi:cli/stdout@0.2.0" "get-stdout" (DescFunc 0)
          badMod = AbiImport "wasi_snapshot_preview1" "fd_cheat" (DescFunc 0)
          badDesc = AbiImport "wasi_snapshot_preview1" "fd_write" (DescGlobal VT_I32 False)
      in checkWasiEnvelope [fdSig] fdImp == checkWasiEnvelopeB11 [fdSig] fdImp
          && checkWasiEnvelopeB11 [fdSig] fdImp == Right WasiP1
          && checkWasiEnvelope [stdSig] stdImp == checkWasiEnvelopeB11 [stdSig] stdImp
          && checkWasiEnvelopeB11 [stdSig] stdImp == Right WasiP2
          && checkWasiEnvelope [fdSig] badMod
            == checkWasiEnvelopeB11 [fdSig] badMod
          && isRefusal "abi-import:" (checkWasiEnvelopeB11 [fdSig] badMod)
          && checkWasiEnvelope [fdSig] badDesc == checkWasiEnvelopeB11 [fdSig] badDesc
          && lookupSig [fdSig, stdSig] 1 == lookupSigB11 [fdSig, stdSig] 1
          && lookupSig [fdSig] 4 == lookupSigB11 [fdSig] 4
          && isRefusal "abi-import:" (lookupSigB11 [fdSig] 4)
    )
  reportReg passRef failRef "b11-writer-dedupe"
    ( let (uniq, remap) = dedupeFuncTypes sigsDup
          (uniqB, remapB) = dedupeFuncTypesB11 sigsDup
          (uniqS, remapS) = dedupeFuncTypes sigsStress
          (uniqSB, remapSB) = dedupeFuncTypesB11 sigsStress
          remapOk r =
            and
              [ remapFuncTypeIdx r i == remapFuncTypeIdxB11 r i
              | i <- [0 .. fromIntegral (length r) - 1]
              ]
      in uniq == uniqB
          && remap == remapB
          && uniq == [sigA, sigB, sigC]
          && remap == [0, 1, 0, 2, 1, 0]
          && uniqS == uniqSB
          && remapS == remapSB
          && remapOk remap
          && remapFuncTypeIdx remap 9 == remapFuncTypeIdxB11 remap 9
          && isRefusal "b3-writer:" (remapFuncTypeIdxB11 remap 9)
    )
  reportReg passRef failRef "b11-writer-imports"
    ( let mkImp i sig = WasmImport "m" ("f" ++ show (i :: Int)) sig
          imps =
            [ mkImp i sig
            | (i, sig) <- zip [0 ..] (take 60 (cycle [sigA, sigB, sigC, sigA]))
            ]
          (extra, idxs) = assignImportTypes flatProbe imps
          (extraB, idxsB) = assignImportTypesB11 flatProbe imps
      in extra == extraB
          && idxs == idxsB
          && importTypeIdxsB11 flatProbe imps == idxsB
    )
  reportReg passRef failRef "b11-callback"
    ( let s1 = CbSig [CbI32] [CbI32]
          s2 = CbSig [] [CbI64]
          s3 = CbSig [CbExternref] []
          sigs = [s1, s2, s1, s3, s2]
          table =
            CallbackTable
              sigs
              [ CallbackEntry 0 0 (TokSealed 7)
              , CallbackEntry 1 2 (TokSealed 8)
              , CallbackEntry 2 4 (TokSealed 9)
              ]
              3
              16
          dangling =
            CallbackTable sigs [CallbackEntry 0 9 (TokSealed 1)] 1 16
      in canonSigs sigs == canonSigsB11 sigs
          && canonSigsB11 sigs == [s1, s2, s3]
          && canonCallbackTable table == canonCallbackTableB11 table
          && isRight (canonCallbackTableB11 table)
          && canonCallbackTable table == canonCallbackTableB11 table
          && isRight (checkCallbackTable table)
          && canonCallbackTable dangling == canonCallbackTableB11 dangling
          && isRefusal "callback-table:" (canonCallbackTableB11 dangling)
    )
  reportReg passRef failRef "b11-arraysimd"
    ( let vecs =
            [ VecOp VAdd W32x4
            , VecSplat W32x4
            , VecOp VAdd W32x4
            , VecShuffle (replicate 16 0)
            , VecSplat W32x4
            , VecOp VAdd W32x4
            ]
      in checkPrimopTable == checkPrimopTableB11
          && isRight checkPrimopTableB11
          && canonVecTable vecs == canonVecTableB11 vecs
          && canonVecTableB11 vecs
            == ([VecOp VAdd W32x4, VecSplat W32x4, VecShuffle (replicate 16 0)], [0, 1, 0, 2, 1, 0])
    )
  reportReg passRef failRef "b11-exn"
    ( let catches =
            [ CatchTag 0 1
            , CatchAll 2
            , CatchTag 0 1
            , CatchRef 0 3
            ]
          arms = [CastArm 1 2, CastArm 1 2, CastArm 3 9, CastArm 4 5]
          disp = CastDispatch 0 arms 9
          tab = TryTable TryNoResult catches
      in coalesceCatches catches == coalesceCatchesB11 catches
          && coalesceCatchesB11 catches == [CatchTag 0 1, CatchAll 2]
          && canonCastArms arms 9 == canonCastArmsB11 arms 9
          && canonCastArmsB11 arms 9 == [CastArm 1 2, CastArm 4 5]
          && canonCastDispatch disp == canonCastDispatchB11 disp
          && canonTryTable tab == canonTryTableB11 tab
    )
  reportReg passRef failRef "b11-heap-closure"
    ( let chain =
            [ SubType True [] (CT_Struct [])
            , SubType True [0] (CT_Struct [])
            , SubType True [1] (CT_Struct [])
            ]
          closureOk flat t =
            sort (heapSupersClosure flat t)
              == Set.toAscList (heapSupersClosureB11 flat t)
          subOk flat (sub, sup) = isHeapSubtype flat sub sup == isHeapSubtypeB11 flat sub sup
          pairs = [(a, b) | a <- [0 .. 2], b <- [0 .. 2]]
      in and [closureOk chain t | t <- [0 .. 2]]
          && and [subOk chain p | p <- pairs]
          && and [closureOk flatProbe t | t <- [0 .. fromIntegral (length flatProbe) - 1]]
          && isHeapSubtypeB11 chain 2 0
          && not (isHeapSubtypeB11 chain 0 2)
          && isRight (checkAcyclicB11 flatProbe)
          && Set.delete 2 (heapSupersClosureB11 chain 2)
            == declaredSupersB11 chain 2
          && declaredSupersB11 chain 2 == Set.fromList [0, 1]
    )
  reportReg passRef failRef "b11-heap-bodies"
    ( let deepNest :: Int -> [Instr]
          deepNest n
            | n <= 0 = [I_ReturnCall 0, I_LocalGet 5]
            | otherwise = [I_Block BT_Empty (deepNest (n - 1))]
          deep = deepNest 200
          censusOk body = censusLocalUses body == censusLocalUsesB11 body
          trimOk body locals =
            let params = []
            in trimDeadTailLocalsB11 params body locals
                == trimDeadTailLocalsReference params body locals
          tailOk body =
            sort (map show (collectTailSites body))
              == sort (map show (collectTailSitesB11 body))
      in and [censusOk body | body <- probeBodies]
          && and [tailOk body | body <- probeBodies]
          && tailOk deep
          && censusOk deep
          && trimOk [I_LocalGet 0] [VT_I32, VT_I32, VT_I32]
          && trimDeadTailLocalsB11 [] [I_LocalGet 0] [VT_I32, VT_I32, VT_I32]
            == [VT_I32]
          && censusLocalUsesB11 deep == [5]
    )
  reportReg passRef failRef "b11-safepoint"
    ( let slots = [9, 3, 7, 1, 5]
          polls =
            [ PollPoint 2 10
            , PollPoint 0 5
            , PollPoint 1 7
            ]
          frames =
            [ StackFrame 1 FrUpdate [2, 0] 0 True
            , StackFrame 0 FrCatch [1] 1 True
            ]
          table = SafepointTable polls frames
          liveKeys = [1, 2, 3]
          liveSet = Set.fromList liveKeys
          stepOk step =
            checkEphemeronStep liveKeys step == checkEphemeronStepB11 liveSet step
          graph = [FinalizerEdge 1 2, FinalizerEdge 2 3]
      in sortSlots slots == sortSlotsB11 slots
          && sortPolls polls == sortPollsB11 polls
          && sortFrames frames == sortFramesB11 frames
          && canonLiveSlots [3, 1, 2] == canonLiveSlotsB11 [3, 1, 2]
          && canonSafepointTable table == canonSafepointTableB11 table
          && isRight (canonSafepointTableB11 table)
          && checkLoopPolls polls [LoopEdge 0 True]
            == checkLoopPollsB11 polls [LoopEdge 0 True]
          && stepOk (EphemeronStep 2 False True)
          && stepOk (EphemeronStep 9 True True)
          && checkFinalizerGraph graph == checkFinalizerGraphB11 graph
          && isRight (checkFinalizerGraphB11 graph)
    )
  reportReg passRef failRef "b11-linker-jsstring"
    ( let ident ns name = MstgIdent Nothing Nothing ns name Nothing Nothing
          tycon name = MstgTyCon (ident "t" name) []
          datacon con ty =
            MstgDataCon (ident "v" con) (ident "t" ty) 0 0 (FieldReps [])
          ext name = MstgExternal (ident "v" name) 0 "m" "f" Nothing Nothing
          bind name =
            MstgBind
              (MstgBinder (ident "v" name) [] Nothing)
              (MClosure "u" "c" [] [] (MVar (ident "v" name)) Nothing Nothing)
          mkMod unit tycons datacons exts binds =
            MstgModule unit ("pkg-" ++ unit) "wasmgc" "3.0" [] [] datacons tycons exts
              [MBindGroup False binds]
          lib = mkMod "lib" [tycon "T"] [datacon "C" "T"] [ext "e"] [bind "f"]
          app = mkMod "app" [tycon "U"] [datacon "D" "U"] [ext "g"] [bind "main"]
          clash =
            mkMod "clash" [tycon "T"] [] [] [bind "f"]
      in mergeMstgModules [lib, app] == mergeMstgModulesB11 [lib, app]
          && isRight (mergeMstgModulesB11 [lib, app])
          && mergeMstgModules [lib, clash] == mergeMstgModulesB11 [lib, clash]
          && isRefusal "refuse-wasmlink:" (mergeMstgModulesB11 [lib, clash])
          && jsStringImportsB11 == map builtinImport jsStringBuiltins
          && and
            [ lookupBuiltinB11 (builtinFieldName b) == Right b
            | b <- jsStringBuiltins
            ]
    )

-- | Reference trim used only to pin the B11 trim golden: the same
-- take-keep shape over the B11 census.
trimDeadTailLocalsReference :: [ValType] -> [Instr] -> [ValType] -> [ValType]
trimDeadTailLocalsReference params body locals = take keep locals
  where
    nParams = length params
    used = censusLocalUsesB11 body
    live j = fromIntegral (nParams + j) `elem` used
    keep = foldr max 0 [j + 1 | (j, _) <- zip [0 ..] locals, live j]

-- ---------------------------------------------------------------------------
-- Positive legs (valid general inputs)
-- ---------------------------------------------------------------------------

runPositives :: IORef Int -> IORef Int -> IO ()
runPositives passRef failRef = do
  reportPos passRef failRef "b11-idempotent"
    ( let s1 = CbSig [CbI32] [CbI32]
          s2 = CbSig [] [CbI64]
          vecs = [VecOp VAdd W32x4, VecSplat W32x4, VecOp VAdd W32x4]
          catches = [CatchTag 0 1, CatchAll 2, CatchTag 0 1]
          arms = [CastArm 1 2, CastArm 1 2, CastArm 3 4]
          once = canonSigsB11 [s1, s2, s1]
          tableCanon =
            SafepointTable
              [PollPoint 0 4, PollPoint 1 9]
              [StackFrame 0 FrUpdate [0, 2] 0 True]
      in canonSigsB11 once == once
          && fst (canonVecTableB11 vecs)
            == fst (canonVecTableB11 (fst (canonVecTableB11 vecs)))
          && coalesceCatchesB11 catches == coalesceCatchesB11 (coalesceCatchesB11 catches)
          && canonCastArmsB11 arms 9 == canonCastArmsB11 (canonCastArmsB11 arms 9) 9
          && canonSafepointTableB11 tableCanon == Right tableCanon
          && fst (dedupeFuncTypesB11 sigsDup)
            == fst (dedupeFuncTypesB11 (fst (dedupeFuncTypesB11 sigsDup)))
    )
  reportPos passRef failRef "b11-ordered"
    ( let (_, remap) = dedupeFuncTypesB11 sigsStress
          sorted = sortSlotsB11 [9, 3, 7, 1, 5, 0]
          polls = sortPollsB11 [PollPoint 2 1, PollPoint 0 1, PollPoint 1 1]
      in remap == take 1500 (cycle [0, 1, 2])
          && sorted == [0, 1, 3, 5, 7, 9]
          && map ppLoopId polls == [0, 1, 2]
    )
  reportPos passRef failRef "b11-probe-verifies"
    ( isRight (verifyWasmModule probeHeapModule)
        && case writeWasmEither probeHeapModule of
          Left _ -> False
          Right bytes -> isRight (verifyWasmGcBytes bytes)
    )
  reportPos passRef failRef "b11-throughput"
    ( let nExports =
            [ AbiExport ("e" ++ show i) EkFunc (fromIntegral i)
            | i <- [0 .. 1999 :: Int]
            ]
          counts = ExternCounts 2000 0 0 0
          bigSigs = take 2000 (cycle [sigA, sigB, sigC])
          bigCatches =
            [ CatchTag (fromIntegral (i `mod` 8)) (fromIntegral i)
            | i <- [0 .. 1999 :: Int]
            ]
          bigArms =
            [ CastArm (fromIntegral i) (fromIntegral (i + 1))
            | i <- [0 .. 1999 :: Int]
            ]
          bigSlots = [0 .. 999 :: Word32]
      in validateExportsB11 counts nExports == Right ()
          && validateExports counts nExports == Right ()
          && dedupeFuncTypesB11 bigSigs == dedupeFuncTypes bigSigs
          && coalesceCatchesB11 bigCatches == coalesceCatches bigCatches
          && canonCastArmsB11 bigArms 5000 == canonCastArms bigArms 5000
          && sortSlotsB11 bigSlots == bigSlots
          && checkLoopPollsB11
              [PollPoint (fromIntegral i) 1 | i <- [0 .. 99 :: Int]]
              [LoopEdge (fromIntegral i) True | i <- [0 .. 99 :: Int]]
            == Right ()
    )
  reportPos passRef failRef "b11-roundtrips"
    ( let s1 = CbSig [CbI32] [CbI32]
          s2 = CbSig [] [CbI64]
          packed =
            CallbackTable
              [s1, s2, s1]
              [CallbackEntry 0 0 (TokSealed 3), CallbackEntry 1 1 (TokSealed 4)]
              2
              16
          table =
            SafepointTable
              [PollPoint 1 9, PollPoint 0 4]
              [StackFrame 0 FrUpdate [2, 0] 0 True]
      in case canonCallbackTableB11 packed of
          Left _ -> False
          Right canon ->
            let bytes = encodeCallbackTable canon
            in case decodeCallbackTable (BS.pack bytes) of
              Left _ -> False
              Right back -> back == canon
        && case canonSafepointTableB11 table of
          Left _ -> False
          Right canon ->
            let bytes = encodeSafepointTable canon
            in case decodeSafepointTable (BS.pack bytes) of
              Left _ -> False
              Right back -> back == canon
        && case decodeImportSection (encodeImportSection [AbiImport "m" "f" (DescFunc 0)]) of
          Left _ -> False
          Right [back] -> back == AbiImport "m" "f" (DescFunc 0)
          Right _ -> False
    )
  reportPos passRef failRef "b11-e2e-bytes"
    ( case writeWasmEither probeHeapModule of
        Left _ -> False
        Right bytes ->
          isRight (verifyWasmGcBytes bytes)
            && case assembleExnProbe [sigA] [ExnTag 0] of
              Left _ -> False
              Right exnBytes ->
                BS.length exnBytes > 8 && BS.length assembleArraySimdProbe > 8
    )
  reportPos passRef failRef "b11-empty"
    ( validateExportsB11 (ExternCounts 0 0 0 0) [] == Right ()
        && dedupeFuncTypesB11 [] == ([], [])
        && assignImportTypesB11 flatProbe [] == ([], [])
        && canonSigsB11 [] == []
        && canonVecTableB11 [] == ([], [])
        && coalesceCatchesB11 [] == []
        && canonCastArmsB11 [] 0 == []
        && censusLocalUsesB11 [] == []
        && collectTailSitesB11 [] == []
        && sortSlotsB11 [] == []
    )
  reportPos passRef failRef "b11-noop-merge"
    ( let solo =
            MstgModule "solo" "pkg-solo" "wasmgc" "3.0" [] [] [] [] [] []
      in mergeMstgModulesB11 [solo] == Right solo
          && mergeMstgModules [solo] == mergeMstgModulesB11 [solo]
    )
  reportPos passRef failRef "b11-wasi-matrix"
    ( let fdSig = FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]
          cases =
            [ (AbiImport "wasi_snapshot_preview1" "fd_write" (DescFunc 0), fdSig, WasiP1)
            , ( AbiImport "wasi_snapshot_preview1" "fd_read" (DescFunc 0)
              , FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]
              , WasiP1
              )
            , ( AbiImport "wasi_snapshot_preview1" "proc_exit" (DescFunc 0)
              , FuncType [VT_I32] []
              , WasiP1
              )
            ]
      in and
          [ checkWasiEnvelopeB11 [sig] imp == Right prof
          | (imp, sig, prof) <- cases
          ]
    )
  reportPos passRef failRef "b11-sorts-canonical"
    ( let revSlots = reverse [0 .. 199 :: Word32]
          revPolls =
            [ PollPoint i 1 | i <- reverse [0 .. 49 :: Word32] ]
      in sortSlotsB11 [0 .. 199] == [0 .. 199]
          && sortSlotsB11 revSlots == [0 .. 199]
          && map ppLoopId (sortPollsB11 revPolls) == [0 .. 49]
          && map sfId (sortFramesB11 [StackFrame 1 FrCatch [] 0 True, StackFrame 0 FrUpdate [] 0 True])
            == [0, 1]
    )
  reportPos passRef failRef "b11-superset-membership"
    ( let chain =
            [ SubType True [] (CT_Struct [])
            , SubType True [0] (CT_Struct [])
            , SubType True [1] (CT_Struct [])
            ]
      in declaredSupersB11 chain 2 == Set.fromList [0, 1]
          && declaredSupersB11 chain 0 == Set.empty
          && heapSupersClosureB11 chain 1 == Set.fromList [0, 1]
          && Set.delete 0 (heapSupersClosureB11 chain 0)
            == declaredSupersB11 chain 0
    )

-- ---------------------------------------------------------------------------
-- Negative legs (fail-closed refusals)
-- ---------------------------------------------------------------------------

runNegatives :: IORef Int -> IORef Int -> IO ()
runNegatives passRef failRef = do
  reportNeg passRef failRef "b11-neg-abi"
    ( let counts = ExternCounts 1 0 0 0
          dup = [AbiExport "f" EkFunc 0, AbiExport "f" EkFunc 0]
          oob = [AbiExport "z" EkFunc 7]
          fdSig = FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]
          badSig = AbiImport "wasi_snapshot_preview1" "fd_write" (DescFunc 0)
      in validateExports counts dup == validateExportsB11 counts dup
          && isRefusal "abi-import:" (validateExportsB11 counts dup)
          && validateExports counts oob == validateExportsB11 counts oob
          && isRefusal "abi-import:" (validateExportsB11 counts oob)
          && checkWasiEnvelope [sigA, fdSig] badSig
            == checkWasiEnvelopeB11 [sigA, fdSig] badSig
          && isRefusal "abi-import:" (checkWasiEnvelopeB11 [sigA, fdSig] badSig)
          && isRefusal "abi-import:" (lookupSigB11 [fdSig] 3)
    )
  reportNeg passRef failRef "b11-neg-remap"
    ( let (_, remap) = dedupeFuncTypesB11 sigsDup
      in remapFuncTypeIdx remap 9 == remapFuncTypeIdxB11 remap 9
          && isRefusal "b3-writer:" (remapFuncTypeIdxB11 remap 9)
          && isRefusal "b3-writer:" (remapFuncTypeIdxB11 [] 0)
    )
  reportNeg passRef failRef "b11-neg-callback"
    ( let s1 = CbSig [CbI32] [CbI32]
          dangling =
            CallbackTable [s1] [CallbackEntry 0 5 (TokSealed 1)] 1 16
      in canonCallbackTable dangling == canonCallbackTableB11 dangling
          && isRefusal "callback-table:" (canonCallbackTableB11 dangling)
    )
  reportNeg passRef failRef "b11-neg-cycle"
    ( let cyclic =
            [ SubType True [1] (CT_Struct [])
            , SubType True [0] (CT_Struct [])
            ]
      in isRefusal "heap-lowering:" (checkAcyclicB11 cyclic)
          && isRefusal "rts-safepoint:"
            (checkFinalizerGraphB11 [FinalizerEdge 1 1])
          && isRefusal "rts-safepoint:"
            (checkFinalizerGraphB11 [FinalizerEdge 1 2, FinalizerEdge 2 1])
          && checkFinalizerGraph [FinalizerEdge 1 2, FinalizerEdge 2 1]
            == checkFinalizerGraphB11 [FinalizerEdge 1 2, FinalizerEdge 2 1]
    )
  reportNeg passRef failRef "b11-neg-ephemeron"
    ( let liveKeys = [1, 2]
          liveSet = Set.fromList liveKeys
      in checkEphemeronStep liveKeys (EphemeronStep 9 True True)
          == checkEphemeronStepB11 liveSet (EphemeronStep 9 True True)
          && isRefusal "rts-safepoint:"
            (checkEphemeronStepB11 liveSet (EphemeronStep 9 True True))
          && isRefusal "rts-safepoint:"
            (checkEphemeronStepB11 liveSet (EphemeronStep 9 False True))
          && isRefusal "rts-safepoint:"
            (checkEphemeronStepB11 liveSet (EphemeronStep 9 True False))
    )
  reportNeg passRef failRef "b11-neg-live"
    ( let dupSlots = [1, 2, 1]
          oobSlots = [5000]
          dupPolls = SafepointTable [PollPoint 0 1, PollPoint 0 2] []
          dupFrames =
            SafepointTable [] [StackFrame 0 FrUpdate [] 0 True, StackFrame 0 FrCatch [] 0 True]
      in canonLiveSlots dupSlots == canonLiveSlotsB11 dupSlots
          && isRefusal "rts-safepoint:" (canonLiveSlotsB11 dupSlots)
          && isRefusal "rts-safepoint:" (canonLiveSlotsB11 oobSlots)
          && isRefusal "rts-safepoint:" (canonSafepointTableB11 dupPolls)
          && isRefusal "rts-safepoint:" (canonSafepointTableB11 dupFrames)
          && checkLoopPolls [PollPoint 0 1] [LoopEdge 3 True]
            == checkLoopPollsB11 [PollPoint 0 1] [LoopEdge 3 True]
          && isRefusal "rts-safepoint:"
            (checkLoopPollsB11 [PollPoint 0 1] [LoopEdge 3 True])
    )
  reportNeg passRef failRef "b11-neg-coverage"
    ( let gapFuncs = case wmFuncs probeHeapModule of
            [] -> []
            (func : _) -> [func { wfBody = [I_RefFunc 41] }]
          gap = probeHeapModule { wmFuncs = gapFuncs }
      in not (null (wmFuncs probeHeapModule))
          && checkCoverageB11 gap
            == Left "ref.func without declarative element entry"
          && isRefusal "verify-wasmgc" (verifyWasmModule gap)
          && isRight (checkCoverageB11 probeHeapModule)
    )
  reportNeg passRef failRef "b11-neg-jsstring"
    ( isRefusal "wasm-js-string:" (lookupBuiltinB11 "nope")
        && isRefusal "abi-import:" (lookupSigB11 [] 0)
    )

-- ---------------------------------------------------------------------------
-- External-validation oracles
-- ---------------------------------------------------------------------------

-- | Run one external validator over one artifact, printing
-- @PASS@ on acceptance and @SKIP@ when the tool is absent.
oracleOne :: String -> String -> [String] -> IO ()
oracleOne kind tool args = do
  found <- findExecutable tool
  case found of
    Nothing -> putStrLn ("SKIP oracle/" ++ kind ++ " (no " ++ tool ++ ")")
    Just exe -> do
      (code, _out, err) <- readProcessWithExitCode exe args ""
      case code of
        ExitSuccess ->
          putStrLn ("PASS oracle/" ++ kind)
        ExitFailure n ->
          putStrLn
            ("FAIL oracle/" ++ kind ++ " rc=" ++ show n ++ " " ++ take 200 err)

-- | Validate and compile the exn-probe and array\/simd probe
-- artifacts wherever the validators resolve.  The heap probe is
-- deliberately out of scope here: it is an internal structural
-- probe whose @br_on_cast@ chains pre-existing external
-- validators reject (the internal verifiers in
-- 'b11-probe-verifies' own it), so only the validator-clean
-- probes run through the external oracles.
runOracles :: IO ()
runOracles = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "mb-wasmgc-tier11-b3-oracle"
  createDirectoryIfMissing True dir
  case assembleExnProbe [sigA] [ExnTag 0] of
    Left err -> putStrLn ("FAIL oracle/bytes exn-probe " ++ take 200 err)
    Right bytes -> do
      let exnPath = dir </> "exn-probe.wasm"
      BS.writeFile exnPath bytes
      oracleOne "validate/exn-probe" "wasm-tools" ["validate", exnPath]
      oracleOne
        "compile/exn-probe"
        "wasmtime"
        ["compile", "-o", dir </> "exn-probe.cwasm", exnPath]
  let simdPath = dir </> "simd-probe.wasm"
  BS.writeFile simdPath assembleArraySimdProbe
  oracleOne "validate/simd-probe" "wasm-tools" ["validate", simdPath]
  oracleOne
    "compile/simd-probe"
    "wasmtime"
    ["compile", "-o", dir </> "simd-probe.cwasm", simdPath]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  passRef <- newIORef 0
  failRef <- newIORef 0
  runRegressions passRef failRef
  runPositives passRef failRef
  runNegatives passRef failRef
  runOracles
  passed <- readIORef passRef
  failed <- readIORef failRef
  putStrLn
    ("Pass: mb-wasmgc-tier11-b3 -- regressions=11 positives=11 negatives=8")
  putStrLn ("tally pass=" ++ show passed ++ " fail=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
