-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained verification for the @perf/native-bco-v2-b3@ slice:
-- BCOv2 bytecode codec/bundle/interp/verifier, Arm64MstgCodegen and
-- HostVmFfi O(N log N) optimization under @native-hs/codegen/@.
--
-- The slice keeps every emitted byte identical while moving the hot
-- paths from quadratic @(++)@/@nub@/@elem@ scans and repeated linear
-- table walks to strict 'Builder'/'Map'/'Set'/'IntMap' single passes
-- and fused lowering traversals (See Note [B3 BcoV2 HostVm Perf] in
-- every owned module; INV-QUAL-006: no benchmark-name special-casing
-- anywhere in this section):
--
-- * 'Arm64MstgCodegen': difference-list builder with an indexed
--   local table ('emptyBuilderB3', 'emitWB3', 'emitRelocWB3',
--   'newLabelB3', 'defLabelB3', 'branchLocalB3', 'finishBuilderB3')
--   and single-'Builder' framing ('wordsLEB3');
-- * 'BcoV2Ast': fused register census ('regsUsedFunB3'), fused
--   pool/site indexing ('poolAndSiteIdxFunB3'), and indexed
--   validation ('validateModuleB3');
-- * 'BcoV2Codec': fused UTF-8 framing ('utf8BuilderB3', 'utf8B3',
--   'putTextB3'), single-pass feature mask ('featureMaskB3'), and
--   single-materialization framing ('encodeBcoV2B3');
-- * 'BcoV2Bundle': indexed linking ('checkDuplicatesB3',
--   'collectExportsB3', 'checkClashB3', 'linkBundleB3');
-- * 'BcoV2FileVerify': pure file-boundary gate ('verifyBytesB3');
-- * 'BcoV2Interp': difference-list root scan ('gcRootsB3',
--   'frameRootsB3', 'pickRootsB3'), single-pass heap fold
--   ('heapRefsB3'), indexed entry lookup ('findFunB3'), indexed
--   publication gate ('memberRefSetB3', 'checkRecRefsB3'), and strict
--   hex fold ('parseHexB3');
-- * 'BcoV2Verifier': indexed dataflow facts ('FlowFactB3',
--   'entryFactB3', 'factToB3', 'flowFactFromB3', 'lookupIxB3',
--   'setIxB3', 'regInitB3', 'stepFactB3', 'joinFactB3',
--   'joinSortPairB3', 'runFlowB3', 'checkSafepointB3');
-- * 'HostVmFfiAst': sorted de-duplication ('orderedNubB3') and fused
--   manifest digest ('manifestHashB3');
-- * 'HostVmFfiSurfaceParser': single-traversal helpers ('trimB3',
--   'breakOnLastB3', 'validHsNameB3', 'stripWrappedB3') and the fused
--   entry point ('parseSurfaceB3');
-- * 'HostVmFfiVerifier': indexed manifest ('verifyManifestB3'),
--   indexed class pool ('poolIndexB3', 'parseJvmClassB3'), fused
--   haystack gates ('verifyJvmClassBytesB3',
--   'verifyWasmHostBytesB3'), and precompiled allowlists
--   ('AllowlistB3', 'compileAllowlistB3', 'matchCompiledJavaB3',
--   'matchCompiledJsB3', 'compileClrAllowlistB3',
--   'matchCompiledClrB3');
-- * 'CabalJvmSources': difference-list entry accumulation
--   ('parseCabalJvmSourcesB3') and single-pass flag merge
--   ('mergeFlagsB3');
-- * 'DirectNativeCasStore': precomputed name set ('fnNameSetB3',
--   'sccKeyB3'), strict word load ('getU64B3'), indexed owner
--   resolution ('atomIndexB3', 'fnAtomsOfB3'), and fused atom framing
--   ('encodeAtomB3', 'encodeSccB3'), pinned by source-shape legs in
--   the pytest triad (its @Mstg@ imports are absent from sparse
--   worktrees, so this binary cannot link it).
--
-- Every leg prints @PASS@/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: agreement pins (B3 shapes value-identical to the legacy
-- paths), positive pins (valid general, boundary, and scaled
-- inputs), and negative pins (corrupt/out-of-contract inputs fail
-- closed deterministically).
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wincomplete-patterns -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers -package directory -package filepath \
-- >   -inative-hs/codegen -i<stubdir> \
-- >   -main-is Main native-hs/codegen/PerfNativeBcoV2B3Check.hs \
-- >   -outputdir <work>/obj -o <work>/perf-native-bco-v2-b3-check
--
-- The @\<stubdir\>@ supplies build-only shims for modules absent
-- from sparse worktrees (@MstgCasHasher@, @PeCliVerifier@); every
-- agreement leg compares B3 against legacy under the same shim, so
-- the equalities are implementation-independent.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word32)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import Arm64MstgCodegen
import BcoV2Ast hiding (RefLifted, RefUnlifted)
import qualified BcoV2Ast as Ast
import BcoV2Bundle
import BcoV2Codec
import BcoV2FileVerify (verifyBytesB3)
import BcoV2Interp
import BcoV2Verifier
import CabalJvmSources
import CodeAtom (RelocKind (..))
import HostVmFfiAst
import HostVmFfiSurfaceParser
import HostVmFfiVerifier

-- ---------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------

data Counts = Counts
  { cPass :: !Int
  , cFail :: ![(String, String)]
  }

newCounts :: IO (IORef Counts)
newCounts = newIORef (Counts 0 [])

check :: IORef Counts -> Bool -> String -> IO ()
check ref True _ = modifyIORef' ref (\c -> c { cPass = cPass c + 1 })
check ref False msg =
  modifyIORef' ref (\c -> c { cFail = (msg, "") : cFail c })

checkEq :: (Eq a, Show a) => IORef Counts -> a -> a -> String -> IO ()
checkEq ref want got label =
  check ref (want == got)
    (label ++ ": want " ++ show want ++ " got " ++ show got)

-- ---------------------------------------------------------------
-- Shared fixtures
-- ---------------------------------------------------------------

arity0 :: ArityInfo
arity0 = case mkArityInfo 0 0 0 of
  Right a -> a
  Left _ -> error "fixture: bad arity0"

arity1 :: ArityInfo
arity1 = case mkArityInfo 2 1 1 of
  Right a -> a
  Left _ -> error "fixture: bad arity1"

fixtureFun :: String -> BcoV2Fun
fixtureFun name = BcoV2Fun
  { funName = name
  , funWidth = W64
  , funArity = arity0
  , funResult = ResultShape []
  , funEnv = EnvLayout [] []
  , funCode = [ConstW (RegW 0) 0, MovW (RegW 1) (RegW 0), Return 1]
  , funPrimSites =
      [PrimSite (PrimDesc PInt "add" SWord64 1) [OpW (RegW 0)] [ResW (RegW 2)]]
  , funCallSites =
      [CallSite (KnownTarget (LocalFun 0)) [] [] arity0 (ResultShape [])]
  , funForeignSites =
      [ForeignSite (ForeignDesc "ff" "ccall" ForeignUnsafe [] []) [] []]
  , funConSites =
      [ConSite (ConDesc "T" "C" 0 [FW SWord64]) (RegR 0) [OpW (RegW 0)]]
  , funClosureSites =
      [ ClosureSite
          (ClosureDesc (LocalFun 0) (EnvLayout [SWord64] [Ast.RefLifted]) arity1 Updatable)
          (RegR 1)
          [OpW (RegW 0), OpR (RegR 0)]
      ]
  , funRecGroups =
      [ RecGroupSite
          [ ClosureSite
              (ClosureDesc (LocalFun 0) (EnvLayout [] []) arity0 Reentrant)
              (RegR 2)
              []
          ]
      ]
  , funSwitches = [SwitchSite (RegW 0) [(0, 2)] (Just 1)]
  , funReturns = [ReturnSite [], ReturnSite [OpW (RegW 1)]]
  }

fixtureModule :: String -> String -> BcoV2Module
fixtureModule unit modul = BcoV2Module
  { modUnit = unit
  , modModule = modul
  , modProfile = jvm64Profile
  , modFuns = [fixtureFun "f"]
  , modConsts = ConstPool [CWord SWord64 7]
  , modImports = []
  , modExports = [BcoV2Export "f" 0]
  , modDebug = [(0, [(1, BreakInfo "occ" (SourceSpan "f.hs" 1 2))])]
  , modLive = [(0, liveRefMap [(2, [RegR 1])])]
  }

-- | Minimal verifier function with a join point (both predecessors
-- agree) for fixpoint agreement pins.
branchFunc :: BcoV2Func
branchFunc = BcoV2Func
  { fnName = "branch"
  , fnMode = Mode32
  , fnReserved = 0
  , fnScalarExtent = 4
  , fnRefExtent = 3
  , fnArgsW = 2
  , fnArgsR = 1
  , fnArgSorts = [RefLifted]
  , fnInstrs =
      [ BcoV2Instr Mode32 (OConstW (WReg 0) 1)
      , BcoV2Instr Mode32 (OBranch (WReg 0) 3)
      , BcoV2Instr Mode32 (OConstW (WReg 1) 2)
      , BcoV2Instr Mode32 (OJmp 4)
      , BcoV2Instr Mode32 (OConstW (WReg 1) 3)
      , BcoV2Instr Mode32 (OReturn [WReg 1])
      ]
  , fnCallDescs = []
  , fnPrimDescs = []
  , fnResults = BcoV2ResultShape [WordRep]
  , fnSafepoints = []
  , fnConstPoolSize = 4
  , fnRefTableSize = 2
  , fnRefTableSorts = [RefLifted, RefOpaque]
  , fnEnvSize = 2
  , fnConArity = [2]
  }

-- | Verifier function whose predecessors disagree on a reference
-- sort with no opaque widening (merge-conflict refusal pin).
mergeFuncB3 :: BcoV2Func
mergeFuncB3 = branchFunc
  { fnName = "merge-conflict"
  , fnScalarExtent = 2
  , fnRefExtent = 2
  , fnArgsW = 1
  , fnArgsR = 1
  , fnArgSorts = [RefUnlifted]
  , fnInstrs =
      [ BcoV2Instr Mode32 (OBranch (WReg 0) 3)
      , BcoV2Instr Mode32 (OMovR (RReg 1) (RReg 0))
      , BcoV2Instr Mode32 (OJmp 4)
      , BcoV2Instr Mode32 (OConstR (RReg 1) 0)
      , BcoV2Instr Mode32 (OReturn [])
      ]
  , fnResults = BcoV2ResultShape []
  , fnSafepoints = []
  }

-- ---------------------------------------------------------------
-- Agreement legs: B3 shapes value-identical to the legacy paths
-- ---------------------------------------------------------------

agreementArm64 :: IORef Counts -> IO ()
agreementArm64 ref = do
  let legacy b = finishBuilder b
      ops b = (emitW 0xD503201F . emitW 0x91000420) b
      opsB b = (emitWB3 0xD503201F . emitWB3 0x91000420) b
  checkEq ref (legacy (ops emptyBuilder)) (finishBuilderB3 (opsB emptyBuilderB3)) "A1 builder-words"
  -- Labels, locals, and cross-atom relocs.
  let (l0, b0) = newLabel emptyBuilder
      b1 = defLabel l0 b0
      b2 = branchLocal 0x14000000 Arm64Branch26 l0 b1
      b3 = emitRelocW 0x94000000 Arm64Branch26 "ext.sym" 8 b2
      (l0B, c0) = newLabelB3 emptyBuilderB3
      c1 = defLabelB3 l0B c0
      c2 = branchLocalB3 0x14000000 Arm64Branch26 l0B c1
      c3 = emitRelocWB3 0x94000000 Arm64Branch26 "ext.sym" 8 c2
  checkEq ref (finishBuilder b3) (finishBuilderB3 c3) "A2 labels-relocs"
  -- Refusal parity: undefined label and duplicate fixup.
  let badLegacy = finishBuilder (branchLocal 0x14000000 Arm64Branch26 99 emptyBuilder)
      badB3 = finishBuilderB3 (branchLocalB3 0x14000000 Arm64Branch26 99 emptyBuilderB3)
  checkEq ref badLegacy badB3 "A2 undefined-label refusal"
  let dupLegacy = finishBuilder
        (Builder [0x14000000, 0x14000000] [] [(0, Arm64Branch26, 0), (0, Arm64Branch26, 0)] Map.empty 0)
      dupB3 = finishBuilderB3
        (BuilderB3 ((0x14000000 :) . (0x14000000 :)) 2 id (Map.fromList [(0, [(Arm64Branch26, 0), (Arm64Branch26, 0)])]) Map.empty 0)
  checkEq ref dupLegacy dupB3 "A2 duplicate-fixup refusal"
  -- Golden little-endian framing pin.
  checkEq ref
    (BS.pack [0x78, 0x56, 0x34, 0x12, 0xEF, 0xBE, 0xAD, 0xDE] :: BS.ByteString)
    (BL.toStrict (BB.toLazyByteString (wordsLEB3 [0x12345678, 0xDEADBEEF])))
    "A3 wordsLE golden"

agreementAst :: IORef Counts -> IO ()
agreementAst ref = do
  let f = fixtureFun "f"
  checkEq ref (regsUsedFun f) (regsUsedFunB3 f) "A4 regsUsedFun"
  checkEq ref (regsUsedFun (fixtureFun "g" `withCode` [])) (regsUsedFunB3 (fixtureFun "g" `withCode` [])) "A4 empty-code"
  checkEq ref
    (poolRefsFun f, siteIdxFun f)
    (poolAndSiteIdxFunB3 f)
    "A5 pool-site indexes"
  let m = fixtureModule "u" "A"
  checkEq ref (validateModule m) (validateModuleB3 m) "A6 validateModule valid"
  checkEq ref True (null (validateModule m)) "P6 fixture validates clean"
  let badExport = m { modExports = [BcoV2Export "f" 9] }
  checkEq ref (validateModule badExport) (validateModuleB3 badExport) "A6 bad export"
  checkEq ref False (null (validateModule badExport)) "N6 bad export fails"
  let badDebug = m { modDebug = [(7, [])] }
  checkEq ref (validateModule badDebug) (validateModuleB3 badDebug) "A6 bad debug fun"
  let badPc = m { modDebug = [(0, [(99, BreakInfo "occ" (SourceSpan "f.hs" 1 1))])] }
  checkEq ref (validateModule badPc) (validateModuleB3 badPc) "A6 bad debug pc"
  where
    withCode fun code = fun { funCode = code }

agreementCodec :: IORef Counts -> IO ()
agreementCodec ref = do
  let m = fixtureModule "u" "A"
  checkEq ref (featureMaskFor m) (featureMaskB3 m) "A7 feature mask"
  checkEq ref (0x1F :: Word32) (featureMaskFor m) "P7 mask golden"
  checkEq ref (encodeBcoV2 m) (encodeBcoV2B3 m) "A8 encode valid"
  let uni = (fixtureModule "héllo-unit" "Möd") { modExports = [BcoV2Export "f" 0] }
  checkEq ref (encodeBcoV2 uni) (encodeBcoV2B3 uni) "A8 encode unicode names"
  let trunc = m { modFuns = [(fixtureFun "f") { funWidth = W32 }] }
  checkEq ref (encodeBcoV2 trunc) (encodeBcoV2B3 trunc) "A8 encode truncating"
  checkEq ref (decodeBcoV2 (encodeBcoV2 m)) (Right m) "P8 decode roundtrip"
  checkEq ref (decodeBcoV2 (encodeBcoV2B3 m)) (Right m) "A9 decode B3 bytes"
  checkEq ref (verifyBytesB3 (encodeBcoV2 m)) (Right (1, 3)) "P9 file gate counts"
  checkEq ref (verifyBytesB3 (encodeBcoV2B3 m)) (Right (1, 3)) "A9 file gate B3 bytes"
  case decodeBcoV2 (BS.pack [0, 1, 2, 3]) of
    Left _ -> check ref True "N9 garbage rejected"
    Right _ -> check ref False "N9 garbage rejected: decoded"
  case decodeBcoV2 (BS.take 20 (encodeBcoV2 m)) of
    Left _ -> check ref True "N9 truncated rejected"
    Right _ -> check ref False "N9 truncated rejected: decoded"
  case verifyBytesB3 (BS.pack [0, 1, 2, 3]) of
    Left _ -> check ref True "N9 gate rejects garbage"
    Right _ -> check ref False "N9 gate rejects garbage: accepted"
  let tampered = BS.map (\w -> w + 1) (encodeBcoV2 m)
  case (decodeBcoV2 tampered, verifyBytesB3 tampered) of
    (Left _, _) -> check ref True "N9 gate rejects tampered"
    (_, Left _) -> check ref True "N9 gate rejects tampered"
    _ -> check ref False "N9 gate rejects tampered: accepted"

agreementBundle :: IORef Counts -> IO ()
agreementBundle ref = do
  let modA = fixtureModule "u" "A"
      modB = (fixtureModule "u" "B")
        { modExports = [BcoV2Export "g" 0]
        , modImports = [BcoV2Import "u" "A" "f" arity0]
        }
      good = mkBundle [modA, modB]
  checkEq ref (linkBundle good) (linkBundleB3 good) "A10 link two-module"
  case linkBundle good of
    Right lb -> do
      check ref (Map.size (lbSymbols lb) == 2) "P10 two symbols"
      checkEq ref (resolverFor lb ("u", "A", "f")) (Just ("u", "A", 0)) "P10 resolver"
    Left err -> check ref False ("P10 link failed: " ++ show err)
  let dupMod = mkBundle [modA, modA]
  checkEq ref (linkBundle dupMod) (linkBundleB3 dupMod) "A10 duplicate module"
  checkLeftEq ref (linkBundle dupMod) "N10 duplicate module refused"
  let dupExp = mkBundle [modA { modExports = [BcoV2Export "f" 0, BcoV2Export "f" 0] }]
  checkEq ref (linkBundle dupExp) (linkBundleB3 dupExp) "A10 duplicate export"
  checkLeftEq ref (linkBundle dupExp) "N10 duplicate export refused"
  let badFun = mkBundle [modA { modExports = [BcoV2Export "f" 5] }]
  checkEq ref (linkBundle badFun) (linkBundleB3 badFun) "A10 unknown export fun"
  checkLeftEq ref (linkBundle badFun) "N10 unknown export fun refused"
  let badImp = mkBundle [modB { modImports = [BcoV2Import "u" "Z" "nope" arity0] }]
  checkEq ref (linkBundle badImp) (linkBundleB3 badImp) "A10 unknown import"
  checkLeftEq ref (linkBundle badImp) "N10 unknown import refused"
  let clashMod = modA
        { modExports = [BcoV2Export "ff" 0]
        , modFuns = [(fixtureFun "ff") { funForeignSites =
            [ForeignSite (ForeignDesc "ff" "ccall" ForeignUnsafe [] []) [] []] }]
        }
      clash = mkBundle [clashMod]
  checkEq ref (linkBundle clash) (linkBundleB3 clash) "A10 foreign clash"
  checkLeftEq ref (linkBundle clash) "N10 foreign clash refused"
  checkEq ref (linkBundle (mkBundle [])) (linkBundleB3 (mkBundle [])) "A10 empty bundle"
  checkLeftEq ref (linkBundle (mkBundle [])) "N10 empty bundle refused"
  where
    checkLeftEq r e label = case e of
      Left _ -> check r True label
      Right _ -> check r False (label ++ ": linked unexpectedly")

agreementInterp :: IORef Counts -> IO ()
agreementInterp ref = do
  let entry = (fixtureFun "main")
        { funArity = case mkArityInfo 1 0 1 of
            Right a -> a
            Left _ -> error "fixture: bad entry arity"
        }
      mdl = (fixtureModule "u" "M")
        { modFuns = [entry]
        , modExports = [BcoV2Export "main" 0]
        , modLive = [(0, liveRefMap [(0, [RegR 0])])]
        }
      cfg = Config
        { cfgModules = Map.fromList [(("u", "M"), mdl)]
        , cfgResolve = \_ -> Nothing
        , cfgForeign = Map.empty
        , cfgFuel = 1000
        , cfgBreakAsError = True
        }
  case initMachine cfg ("u", "M") "main" [IR (RInt 42)] of
    Left err -> check ref False ("P12 init failed: " ++ show err)
    Right m -> do
      checkEq ref (gcRoots m) (gcRootsB3 m) "A12 gcRoots"
      checkEq ref [RInt 42] (gcRoots m) "P12 root value"
      checkEq ref [RInt 42] (gcRootsB3 m) "P12 root value B3"
      checkEq ref (0 :: Word32) (actFun (mAct m)) "P12 entry index"
      checkEq ref (findFunB3 ("u", "M") mdl "main") (Right (0, entry)) "P12 findFunB3"
  case findFunB3 ("u", "M") mdl "missing" of
    Left (UnknownFunction _ _ _) -> check ref True "N12 unknown entry refused"
    _ -> check ref False "N12 unknown entry refused: found"
  -- Heap fold agreement on a crafted heap.
  let desc = ClosureDesc (LocalFun 0) (EnvLayout [] []) arity0 Reentrant
      cv = ClosureVal desc "u" "M" [] [IR (RInt 7)]
      heap = Map.fromList
        [ (0, Done (IR (RInt 5)))
        , (1, Done (IW 9))
        , (2, Unevaluated cv)
        , (3, Busy)
        , (4, EnteredOnce)
        , (5, Failed "boom")
        ]
  checkEq ref (heapRefs heap) (heapRefsB3 heap) "A13 heapRefs"
  checkEq ref [RInt 5, RInt 7] (heapRefs heap) "P13 heap values"
  -- Strict hex fold agreement, valid and corrupt.
  checkEq ref (parseHex "1aF" 8 "nibbles") (parseHexB3 "1aF" 8 "nibbles") "A14 hex valid"
  checkEq ref (Right 431 :: Either InterpError Integer) (parseHex "1aF" 8 "nibbles") "P14 hex golden"
  checkEq ref (parseHex "zz" 8 "nibbles") (parseHexB3 "zz" 8 "nibbles") "A14 hex invalid"
  checkEq ref (parseHex "" 8 "nibbles") (parseHexB3 "" 8 "nibbles") "A14 hex empty"
  case parseHex "zz" 8 "nibbles" of
    Left _ -> check ref True "N14 bad hex refused"
    Right _ -> check ref False "N14 bad hex refused: accepted"
  -- Publication gate agreement on a crafted recursive group.
  let thunkSite = ClosureSite
        (ClosureDesc (LocalFun 0) (EnvLayout [] []) arity0 Updatable) (RegR 0) []
      funSite = ClosureSite
        (ClosureDesc (LocalFun 1) (EnvLayout [] []) arity0 Reentrant) (RegR 1) []
      grp = RecGroupSite [thunkSite, funSite]
      dsts = memberRefSetB3 grp
  checkEq ref (Set.fromList [1]) dsts "P15 member set golden"
  checkEq ref (Right ()) (checkRecRefsB3 dsts [OpW (RegW 0), OpR (RegR 5)]) "P15 clean env passes"
  case checkRecRefsB3 dsts [OpR (RegR 1)] of
    Left (ClosureError _) -> check ref True "N15 early reference refused"
    _ -> check ref False "N15 early reference refused: passed"

agreementVerifier :: IORef Counts -> IO ()
agreementVerifier ref = do
  let baseFn = case aFuncs baseValidArtifact of
        (f : _) -> f
        [] -> error "fixture: base artifact has no functions"
  checkEq ref (verifyArtifact baseValidArtifact) (Right ()) "P16 base artifact valid"
  checkEq ref
    (runFlow baseFn)
    (fmap (IM.map flowFactFromB3) (runFlowB3 baseFn))
    "A16 base fixpoint"
  checkEq ref
    (runFlow branchFunc)
    (fmap (IM.map flowFactFromB3) (runFlowB3 branchFunc))
    "A16 branch fixpoint"
  checkEq ref (runFlow mergeFuncB3) (fmap (IM.map flowFactFromB3) (runFlowB3 mergeFuncB3)) "A16 merge conflict"
  case (runFlow mergeFuncB3, runFlowB3 mergeFuncB3) of
    (Left _, Left _) -> check ref True "N16 merge conflict refused"
    _ -> check ref False "N16 merge conflict refused: passed"
  case (runFlow baseFn, runFlowB3 baseFn) of
    (Right facts, Right factsB3) ->
      mapM_ (pinSafepoint baseFn facts factsB3) (fnSafepoints baseFn)
    _ -> check ref False "A17 safepoint: fixpoint failed"
  mapM_ (pinNegative ref) verifyNegativeVectors
  where
    pinSafepoint fn facts factsB3 sp = do
      checkEq ref (checkSafepoint fn facts sp) (checkSafepointB3 fn factsB3 sp) ("A17 safepoint pc=" ++ show (spPc sp))
    pinNegative r (name, art) = case (verifyArtifact art, runFlowB3 (headFn art)) of
      (Left _, _) -> check r True ("N16 vector " ++ name)
      _ -> check r False ("N16 vector " ++ name ++ ": passed")
    headFn art = case aFuncs art of
      (f : _) -> f
      [] -> branchFunc

agreementHostAst :: IORef Counts -> IO ()
agreementHostAst ref = do
  let imp1 = HostImportDecl HostJvm HostUnsafe "java/lang/StringBuilder"
        (HMKStaticMethod "append")
        (HostSig [HTObject "java/lang/String"] (HTObject "java/lang/StringBuilder"))
        "mkSB" "IO ()" 3
      exp1 = HostExportDecl HostJvm "com.acme.Widget" "run" "hsRun" "IO ()" 7
      pol = allowJavaFfi ["java.lang.*", "com.acme.*"] (allowClrFfi [] defaultHostFfiPolicy)
  checkEq ref (verifyManifest pol [imp1] [exp1]) (verifyManifestB3 pol [imp1] [exp1]) "A20 manifest"
  case verifyManifest pol [imp1] [exp1] of
    Right mf -> do
      checkEq ref ["com.acme.Widget", "java/lang/StringBuilder"] (hfmHostRefs mf) "P20 owners golden"
      checkEq ref ["com.acme.Widget"] (hfmExportRoots mf) "P20 roots golden"
    Left err -> check ref False ("P20 manifest failed: " ++ err)
  checkEq ref (manifestHash [] []) (manifestHashB3 [] []) "A20 empty digest"
  checkEq ref (manifestHash [imp1] [exp1]) (manifestHashB3 [imp1] [exp1]) "A20 digest"
  case verifyManifest defaultHostFfiPolicy [imp1] [exp1] of
    Left _ -> check ref True "N20 closed policy refused"
    Right _ -> check ref False "N20 closed policy refused: passed"
  checkEq ref (verifyManifest defaultHostFfiPolicy [imp1] [exp1])
    (verifyManifestB3 defaultHostFfiPolicy [imp1] [exp1]) "N20 closed refusal parity"
  let bad = imp1 { hidOwner = "ghcjvm/rts/Closure" }
  checkEq ref (verifyManifest pol [bad] []) (verifyManifestB3 pol [bad] []) "N20 closure token parity"
  case verifyManifestB3 pol [bad] [] of
    Left _ -> check ref True "N20 closure token refused"
    Right _ -> check ref False "N20 closure token refused: passed"
  -- Precompiled allowlist agreement.
  let allow = ["java.lang.*", "java/util/List", "globalThis.*", "console"]
  checkEq ref
    (map (matchJavaAllowlist allow) ["java.lang.String", "java.util.List", "other.X"])
    (let c = compileAllowlistB3 dotNorm allow
      in map (matchCompiledJavaB3 c) ["java.lang.String", "java.util.List", "other.X"])
    "A21 java allowlist"
  checkEq ref [True, True, False]
    (let c = compileAllowlistB3 dotNorm allow
      in map (matchCompiledJavaB3 c) ["java.lang.String", "java.util.List", "other.X"])
    "P21 java golden"
  checkEq ref
    (map (matchJsAllowlist ["globalThis.*", "console"]) ["globalThis.Array", "console", "globalThis", "other"])
    (let c = compileAllowlistB3 id ["globalThis.*", "console"]
      in map (matchCompiledJsB3 c) ["globalThis.Array", "console", "globalThis", "other"])
    "A21 js allowlist"
  checkEq ref [True, True, False, False]
    (let c = compileAllowlistB3 id ["globalThis.*", "console"]
      in map (matchCompiledJsB3 c) ["globalThis.Array", "console", "globalThis", "other"])
    "P21 js golden"
  checkEq ref
    (map (matchClrAllowlist ["System.Runtime", "Ghc.*"]) ["[System.Runtime]System.String", "[Ghc.Rts]Ghc.Foo", "[Other]X.Y"])
    (let c = compileClrAllowlistB3 ["System.Runtime", "Ghc.*"]
      in map (matchCompiledClrB3 c) ["[System.Runtime]System.String", "[Ghc.Rts]Ghc.Foo", "[Other]X.Y"])
    "A21 clr allowlist"
  where
    dotNorm = map (\c -> if c == '.' then '/' else c)

agreementHostBytes :: IORef Counts -> IO ()
agreementHostBytes ref = do
  let cls = minClassBytes
  checkEq ref (parseJvmClass cls) (parseJvmClassB3 cls) "A22 parse class"
  case parseJvmClass cls of
    Right ci -> do
      checkEq ref "Foo" (jciName ci) "P22 class name"
      checkEq ref [("x", "I")] (jciFields ci) "P22 fields"
      checkEq ref [] (jciMethods ci) "P22 methods"
    Left err -> check ref False ("P22 parse failed: " ++ err)
  checkEq ref (verifyJvmClassBytes cls) (verifyJvmClassBytesB3 cls) "A22 class gate"
  checkEq ref (verifyWasmHostBytes (BS.pack (map (fromIntegral . fromEnum) ("hello world" :: String))))
    (verifyWasmHostBytesB3 (BS.pack (map (fromIntegral . fromEnum) ("hello world" :: String)))) "A22 wasm gate"
  let badCls = evilClassBytes
  checkEq ref (parseJvmClass badCls) (parseJvmClassB3 badCls) "A22 parse evil"
  checkEq ref (verifyJvmClassBytes badCls) (verifyJvmClassBytesB3 badCls) "N22 evil refused parity"
  case verifyJvmClassBytesB3 badCls of
    Left _ -> check ref True "N22 evil refused"
    Right _ -> check ref False "N22 evil refused: passed"
  let badMagic = BS.pack [0, 0, 0, 0]
  checkEq ref (parseJvmClass badMagic) (parseJvmClassB3 badMagic) "N22 bad magic parity"
  case parseJvmClassB3 badMagic of
    Left _ -> check ref True "N22 bad magic refused"
    Right _ -> check ref False "N22 bad magic refused: parsed"
  let evilWasm = BS.pack (map (fromIntegral . fromEnum) ("xx ghcjvm/rts/Thunk yy" :: String))
  checkEq ref (verifyWasmHostBytes evilWasm) (verifyWasmHostBytesB3 evilWasm) "N22 evil wasm parity"
  case verifyWasmHostBytesB3 evilWasm of
    Left _ -> check ref True "N22 evil wasm refused"
    Right _ -> check ref False "N22 evil wasm refused: passed"

-- | Minimal valid @.class@: @Foo@ with one @I x@ field, no methods.
minClassBytes :: BS.ByteString
minClassBytes = BS.pack
  [ 0xCA, 0xFE, 0xBA, 0xBE, 0x00, 0x00, 0x00, 0x34, 0x00, 0x07
  , 0x01, 0x00, 0x03, 0x46, 0x6F, 0x6F
  , 0x07, 0x00, 0x01
  , 0x01, 0x00, 0x10, 0x6A, 0x61, 0x76, 0x61, 0x2F, 0x6C, 0x61, 0x6E, 0x67
  , 0x2F, 0x4F, 0x62, 0x6A, 0x65, 0x63, 0x74
  , 0x07, 0x00, 0x03
  , 0x01, 0x00, 0x01, 0x78
  , 0x01, 0x00, 0x01, 0x49
  , 0x00, 0x00, 0x00, 0x02, 0x00, 0x04, 0x00, 0x00
  , 0x00, 0x01
  , 0x00, 0x00, 0x00, 0x05, 0x00, 0x06, 0x00, 0x00
  , 0x00, 0x00
  ]

-- | Same shape with a forbidden closure token in the pool.
evilClassBytes :: BS.ByteString
evilClassBytes = BS.pack
  ( [ 0xCA, 0xFE, 0xBA, 0xBE, 0x00, 0x00, 0x00, 0x34, 0x00, 0x07
    , 0x01, 0x00, 0x03, 0x46, 0x6F, 0x6F
    , 0x07, 0x00, 0x01
    , 0x01, 0x00, 0x10, 0x6A, 0x61, 0x76, 0x61, 0x2F, 0x6C, 0x61, 0x6E
    , 0x67, 0x2F, 0x4F, 0x62, 0x6A, 0x65, 0x63, 0x74
    , 0x07, 0x00, 0x03
    ]
    ++ [0x01, 0x00, 0x11]
    ++ map (fromIntegral . fromEnum) ("ghcjvm/rts/Closure" :: String)
    ++ [ 0x01, 0x00, 0x01, 0x49
       , 0x00, 0x00, 0x00, 0x02, 0x00, 0x04, 0x00, 0x00
       , 0x00, 0x01
       , 0x00, 0x00, 0x00, 0x05, 0x00, 0x06, 0x00, 0x00
       , 0x00, 0x00
       ]
  )

agreementSurface :: IORef Counts -> IO ()
agreementSurface ref = do
  let src = unlines
        [ "-- surface fixture"
        , ""
        , "foreign import jvm unsafe \"static com.acme.Widget.run (Int32)Void\" runWidget :: IO ()"
        , "foreign export jvm \"com.acme.Widget.onEvent\" onEvent :: IO ()"
        , "foreign import dotnet safe \"static [System.Runtime]System.Text.StringBuilder.Append (Object)Object\" appendSB :: IO ()"
        , "foreign import javascript async \"static Math.max (Double,Double)Double\" jsMax :: IO ()"
        , "not a foreign line"
        ]
  checkEq ref (parseSurface src) (parseSurfaceB3 src) "A23 surface parse"
  case parseSurface src of
    Right (imps, exps) -> do
      checkEq ref 3 (length imps) "P23 three imports"
      checkEq ref 1 (length exps) "P23 one export"
    Left err -> check ref False ("P23 parse failed: " ++ err)
  -- Single-traversal helper golden pins.
  checkEq ref "a b" (trimB3 "  a b  ") "P23 trim golden"
  checkEq ref "" (trimB3 "   ") "P23 trim blank"
  checkEq ref (Just ("A.B", "C")) (breakOnLastB3 '.' "A.B.C") "P23 break golden"
  checkEq ref (Nothing :: Maybe (String, String)) (breakOnLastB3 '.' "ABC") "P23 break absent"
  checkEq ref True (validHsNameB3 "a1") "P23 name golden"
  checkEq ref False (validHsNameB3 "1a") "P23 name digit-start"
  checkEq ref False (validHsNameB3 "x") "P23 name single"
  checkEq ref (Just "x") (stripWrappedB3 "Object(" ')' "Object(x)") "P23 strip golden"
  checkEq ref (Nothing :: Maybe String) (stripWrappedB3 "Object(" ')' "Object(x") "P23 strip missing-end"
  let badKind = "foreign import jvm unsafe \"bogus com.acme.Widget.run (Int32)Void\" w :: T"
  checkEq ref (parseSurface badKind) (parseSurfaceB3 badKind) "N23 bad kind parity"
  case parseSurfaceB3 badKind of
    Left _ -> check ref True "N23 bad kind refused"
    Right _ -> check ref False "N23 bad kind refused: parsed"
  let badTarget = "foreign import jvm2 unsafe \"static A.B.c (Int32)Void\" w :: T"
  checkEq ref (parseSurface badTarget) (parseSurfaceB3 badTarget) "N23 bad target parity"
  case parseSurfaceB3 badTarget of
    Left _ -> check ref True "N23 bad target refused"
    Right _ -> check ref False "N23 bad target refused: parsed"

agreementCabal :: IORef Counts -> IO ()
agreementCabal ref = do
  let content = unlines
        [ "cabal-version: 3.0"
        , "library"
        , "  if os(java25)"
        , "    jvm-sources: A.java, B.class"
        , "  elif flag(debug)"
        , "    jvm-sources: D.java"
        , "  else"
        , "    jvm-sources: \"C dir/C.java\""
        ]
      tgt = defaultCabalTarget
  checkEq ref (parseCabalJvmSources tgt content) (parseCabalJvmSourcesB3 tgt content) "A24 cabal parse"
  checkEq ref (Right ["A.java", "B.class"]) (parseCabalJvmSources tgt content) "P24 if-branch golden"
  checkEq ref (Right ["A.java", "B.class"]) (parseCabalJvmSourcesB3 tgt content) "P24 B3 golden"
  checkEq ref [("a", True), ("b", True)] (mergeFlagsB3 [("a", True)] [("a", False), ("b", True)]) "P24 merge golden"
  let bad = "library\n  jvm-sources: \"unterminated.java\n"
  checkEq ref (parseCabalJvmSources tgt bad) (parseCabalJvmSourcesB3 tgt bad) "N24 unterminated parity"
  case parseCabalJvmSourcesB3 tgt bad of
    Left _ -> check ref True "N24 unterminated refused"
    Right _ -> check ref False "N24 unterminated refused: parsed"

-- ---------------------------------------------------------------
-- Positive scaled legs: single-pass behavior on larger inputs
-- ---------------------------------------------------------------

positiveScaled :: IORef Counts -> IO ()
positiveScaled ref = do
  -- 20k-word builder through both paths.
  let words20k = [fromIntegral i :: Word32 | i <- [0 .. 19999 :: Int]]
      legacy = finishBuilder (foldr (.) id (map emitW words20k) emptyBuilder)
      b3 = finishBuilderB3 (foldr (.) id (map emitWB3 words20k) emptyBuilderB3)
  checkEq ref legacy b3 "P30 20k-word builder"
  case b3 of
    Right (bs, []) -> checkEq ref (20000 * 4) (BS.length bs) "P30 20k bytes"
    Right (_, relocs) ->
      check ref False ("P30 unexpected relocs: " ++ show (length relocs))
    Left err -> check ref False ("P30 builder failed: " ++ err)
  -- 300-function module validates identically.
  let bigMod = (fixtureModule "u" "Big") { modFuns = [fixtureFun ("f" ++ show i) | i <- [0 .. 299 :: Int]] }
  checkEq ref (validateModule bigMod) (validateModuleB3 bigMod) "P31 300-fun validate"
  checkEq ref (encodeBcoV2 bigMod) (encodeBcoV2B3 bigMod) "P31 300-fun encode"
  checkEq ref (featureMaskFor bigMod) (featureMaskB3 bigMod) "P31 300-fun mask"
  -- 300-module bundle links identically.
  let mkMod i = (fixtureModule ("u" ++ show i) "M")
        { modExports = [BcoV2Export ("f" ++ show i) 0]
        , modFuns = [(fixtureFun "f") { funName = "f" ++ show i }]
        }
      bigBundle = mkBundle [mkMod i | i <- [0 .. 299 :: Int]]
  checkEq ref (linkBundle bigBundle) (linkBundleB3 bigBundle) "P32 300-module link"
  case linkBundleB3 bigBundle of
    Right lb -> checkEq ref 300 (Map.size (lbSymbols lb)) "P32 300 symbols"
    Left err -> check ref False ("P32 link failed: " ++ show err)
  -- 5k-declaration surface parses identically.
  let decl i = "foreign import jvm unsafe \"static P.C" ++ show i ++ ".m (Int32)Void\" w" ++ show i ++ " :: T"
      bigSrc = unlines (map decl [0 .. 4999 :: Int])
  checkEq ref (parseSurface bigSrc) (parseSurfaceB3 bigSrc) "P33 5k-decl surface"
  -- Long-string UTF-8 framing parity (ASCII, 2-, 3-, and 4-byte).
  let uniMod = (fixtureModule "uni-\xE9" "M\8364\1F600") { modExports = [BcoV2Export "f" 0] }
  checkEq ref (encodeBcoV2 uniMod) (encodeBcoV2B3 uniMod) "P34 unicode encode"

-- ---------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newCounts
  agreementArm64 ref
  agreementAst ref
  agreementCodec ref
  agreementBundle ref
  agreementInterp ref
  agreementVerifier ref
  agreementHostAst ref
  agreementHostBytes ref
  agreementSurface ref
  agreementCabal ref
  positiveScaled ref
  counts <- readIORef ref
  let passed = cPass counts
      failed = cFail counts
  mapM_ (\(msg, _) -> putStrLn ("FAIL " ++ msg)) (reverse failed)
  putStrLn ("DONE " ++ show passed ++ " " ++ show (length failed))
  if null failed then exitSuccess else exitFailure
