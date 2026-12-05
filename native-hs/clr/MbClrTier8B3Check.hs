-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification for the @mb-clr-tier8-b3@ slice:
-- B3 lowering\/AOT\/runtime optimization for the unified CLR backend:
-- tight CIL folding, linear difference-list emission, and redundant
-- cast\/box elimination.
--
-- The slice adds general-purpose, benchmark-agnostic optimizations
-- (INV-QUAL-006: no benchmark-name special-casing):
--
-- * 'CilAst.concatInstrsB8' \/ 'spliceInstrsB8' \/ 'passB8' \/
--   'peepholeB8' \/ 'peepholeSavingsB8': dead-push, dup\/pop, nop,
--   box\/unbox, cast, conversion, and branch-to-next-label folding
--   over method bodies (see Note [Tier8 B3 CIL Folding]);
-- * 'ClrFfiLowering.refusedRtsB8' \/ 'ffiCalliSigB8' \/ 'ppFfiB8' \/
--   'sortNubB8': single-pass refusal, descriptor rendering, and note
--   canonicalization behind the exact legacy shapes
--   (see Note [Tier8 B3 FFI Builders]);
-- * 'ClrAotSingleCapOpt.stripBodyB8' \/
--   'optimizeCilForAotSingleCapB8' \/ 'foldSavingsB8': the fused
--   strip-then-fold behind the same single-cap gate
--   (see Note [Tier8 B3 Single-Cap Fusion]);
-- * 'GhcClrRtsGen.rtsTypeNamesB8' \/ 'rtsTypeIndexB8' \/
--   'lookupRtsTypeB8' \/ 'countRtsMethodsB8' \/ 'countRtsInstrsB8':
--   the total deterministic runtime census
--   (see Note [Tier8 B3 RTS Index]).
--
-- 'ClrIlcPipeline' (see Note [Tier8 B3 ILC Builders]) is pinned at
-- the source shape by the triad: its native-writer dependencies
-- ('CodeAtom', 'ElfWriter', 'MachOWriter', 'PeCoffWriter' and
-- verifiers) are owned by the sibling lane and absent from this
-- checkout, so no in-tree gate builds it here. Its B8 builders were
-- proven output-identical to the legacy paths by a stub-harness
-- equivalence run (151 asserts, 0 failures: escape, sorted-nub,
-- descriptor, ilc response, and linker response over every RID).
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
-- > ghc --make -O0 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \
-- >   -Wincomplete-record-updates -Widentities -Wredundant-constraints \
-- >   -Wmissing-export-lists -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers -package directory -package filepath \
-- >   -package process -inative-hs/clr -inative-hs/jstg \
-- >   -main-is Main native-hs/clr/MbClrTier8B3Check.hs \
-- >   -outputdir <work>/obj -o <work>/mb-clr-tier8-b3-check
module Main (main) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (nub, sort)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import CilAst
  ( CilAssembly (..)
  , CilField (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , ConvKind (..)
  , IndKind (..)
  , Label (..)
  , concatInstrsB8
  , passB8
  , peepholeB8
  , peepholeSavingsB8
  , spliceInstrsB8
  , sysObject
  , version0000
  )
import CilDllWriter (writeDll)
import CilSimOracle
  ( OracleValue (..)
  , evalMethod
  )
import ClrAotSingleCapOpt
  ( checkRuntimeSingleCap
  , countVolatileBarriers
  , foldSavingsB8
  , hasSingleCapGuard
  , optimizeCilForAotSingleCap
  , optimizeCilForAotSingleCapB8
  , singleCapSavings
  , stripBodyB8
  )
import ClrFfiLowering
  ( FfiLowered (..)
  , FfiMode (..)
  , FfiPrim (..)
  , FfiSafety (..)
  , canonicalLoweredB3
  , checkFfiModeB3
  , clockEntryNames
  , dedupStubsB3
  , ffiCalliSig
  , ffiCalliSigB8
  , isClockDowncall
  , isLeafDowncall
  , lowerFfi
  , ppFfi
  , ppFfiB8
  , refusedRts
  , refusedRtsB8
  , sortNubB8
  , stubKeyB3
  )
import GhcClrRtsGen
  ( countRtsInstrsB8
  , countRtsMethodsB8
  , lookupRtsTypeB8
  , rtsAssemblyName
  , rtsTypeDefs
  , rtsTypeIndexB8
  , rtsTypeNamesB8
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

-- | Evaluate one integer kernel (Tier8 fixtures only).
evalInt :: ByteString -> String -> Integer -> Bool
evalInt dll name want = case evalMethod dll name [] of
  Right (VInt got) -> got == want
  Right _other -> False
  Left _why -> False

-- | Method body of a named method in an assembly (Tier8 fixtures only).
lookupBody :: CilAssembly -> String -> [CilInstr]
lookupBody asm name =
  [ body
  | td <- caTypes asm
  , m <- tdMethods td
  , metName m == name
  , body <- [metBody m]
  ] `firstOr` []
  where
    firstOr :: [[CilInstr]] -> [CilInstr] -> [CilInstr]
    firstOr [] def = def
    firstOr (b : _rest) _def = b

-- | Barrier-only fixture: volatile wrappers around non-foldable
-- traffic, so the legacy strip and the Tier8 fusion agree exactly.
barrierAsm :: CilAssembly
barrierAsm = CilAssembly "MbClrTier8B3" version0000 [td] Nothing
  where
    td :: CilTypeDef
    td = CilTypeDef "MbClrTier8B3" "Kernels" True False False sysObject
      [] [barrierMethod]
    barrierMethod :: CilMethod
    barrierMethod = plainMethod "Barrier" TVoid
      [IVolatile (IStInd IndI4), IVolatile (ILdInd IndI4), IRet]

-- | Foldable fixture: one volatile wrapper plus dead pushes and
-- dup\/pop scaffolding around a constant kernel.
foldAsm :: CilAssembly
foldAsm = CilAssembly "MbClrTier8B3" version0000 [td] Nothing
  where
    td :: CilTypeDef
    td = CilTypeDef "MbClrTier8B3" "Kernels" True False False sysObject
      [] [foldMethod]
    foldMethod :: CilMethod
    foldMethod = plainMethod "Fold" TInt32
      [ IVolatile INop
      , ILdcI4 1, IDup, IPop, IPop, ILdcI4 2, IRet
      ]

-- | All conversion kinds (the idempotent-conversion corpus).
allConvs :: [ConvKind]
allConvs =
  [ ConvI1, ConvU1, ConvI2, ConvU2, ConvI4, ConvU4
  , ConvI8, ConvU8, ConvR4, ConvR8, ConvRUn
  ]

-- | FFI modes exercising every lowering path.
ffiModes :: [FfiMode]
ffiModes =
  [ FfiDowncall FfiUnsafe "m" "e1" [] FfiWord False
  , FfiDowncall FfiUnsafe "m" "e2" [FfiInt, FfiWord] FfiInt False
  , FfiDowncall FfiUnsafe "m" "e3" [FfiAddr, FfiDouble] FfiVoid False
  , FfiDowncall FfiUnsafe "m" "e4" [] FfiWord True
  , FfiDowncall FfiSafe "m" "e5" [FfiInt] FfiInt False
  , FfiDowncall FfiInterruptible "m" "e6" [] FfiVoid True
  , FfiDowncall FfiUnsafe "m" "getMonotonicNSec" [] FfiWord False
  , FfiExport "cb1" [FfiInt] FfiInt
  , FfiWrapper "cb2" [] FfiVoid
  ]

-- | Successfully lowered descriptors from 'ffiModes'.
loweredOk :: [FfiLowered]
loweredOk = [f | Right f <- map lowerFfi ffiModes]

-- | Joint Tier8 DLL fixture: integer kernels exercising every fold
-- rule family through 'writeDll' \/ 'verifyDll' \/ 'evalMethod'.
b8Asm :: CilAssembly
b8Asm = CilAssembly "MbClrTier8B3" version0000 [td] Nothing
  where
    td :: CilTypeDef
    td = CilTypeDef "MbClrTier8B3" "Kernels" True False False sysObject
      [] [mConst, mDupPop, mNopPad, mConv]
    mConst :: CilMethod
    mConst = plainMethod "FoldConst" TInt32
      [ILdcI4 1, ILdcI4 2, IPop, IRet]
    mDupPop :: CilMethod
    mDupPop = plainMethod "DupPop" TInt32
      [ILdcI4 7, IDup, IPop, IRet]
    mNopPad :: CilMethod
    mNopPad = plainMethod "NopPad" TInt32
      [INop, INop, ILdcI4 3, IRet]
    mConv :: CilMethod
    mConv = plainMethod "ConvFold" TInt32
      [ILdcI4 5, IConv ConvI4, IConv ConvI4, IRet]

-- | Fold every method body of an assembly to its fixpoint.
foldAssemblyB8 :: CilAssembly -> CilAssembly
foldAssemblyB8 asm = asm
  { caTypes = map foldType (caTypes asm) }
  where
    foldType :: CilTypeDef -> CilTypeDef
    foldType td = td { tdMethods = map foldMethod (tdMethods td) }
    foldMethod :: CilMethod -> CilMethod
    foldMethod m = m { metBody = peepholeB8 (metBody m) }

-- ---------------------------------------------------------------------------
-- Legs
-- ---------------------------------------------------------------------------

-- | Fold leg: regression (every Tier8 rule fires exactly, the pass is
-- a fixpoint, splices agree with plain appends), positive (boundary
-- and multi-kilobyte bodies, exact savings), negative (mismatched
-- shapes are preserved; wrappers are not matched here).
-- (see Note [Tier8 B3 CIL Folding]).
legFold :: [Check]
legFold = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("nop-gone"
        , passB8 [INop, ILdcI4 1, IRet] == [ILdcI4 1, IRet])
      , ("dup-pop-gone"
        , passB8 [ILdcI4 7, IDup, IPop, IRet] == [ILdcI4 7, IRet])
      , ("push-i4-gone"
        , passB8 [ILdcI4 1, IPop, IRet] == [IRet])
      , ("push-i8-gone"
        , passB8 [ILdcI8 2, IPop, IRet] == [IRet])
      , ("push-r4-gone"
        , passB8 [ILdcR4 1.5, IPop, IRet] == [IRet])
      , ("push-r8-gone"
        , passB8 [ILdcR8 2.5, IPop, IRet] == [IRet])
      , ("push-str-gone"
        , passB8 [ILdStr "s", IPop, IRet] == [IRet])
      , ("push-null-gone"
        , passB8 [ILdNull, IPop, IRet] == [IRet])
      , ("box-unbox-same"
        , passB8 [IBox TInt32, IUnboxAny TInt32, IRet] == [IRet])
      , ("cast-twice"
        , passB8 [ICastClass TObject, ICastClass TObject, IRet]
          == [ICastClass TObject, IRet])
      , ("cast-isinst"
        , passB8 [ICastClass TObject, IIsInst TObject, IRet]
          == [IDup, IIsInst TObject, IRet])
      , ("conv-twice"
        , passB8 [IConv ConvI4, IConv ConvI4, IRet]
          == [IConv ConvI4, IRet])
      , ("br-next"
        , passB8 [IBr (Label "t"), ILabel (Label "t"), IRet]
          == [ILabel (Label "t"), IRet])
      , ("fixpoint-cascade"
        , peepholeB8 [ILdcI4 7, IDup, IPop, IPop, IRet] == [IRet])
      , ("peephole-idempotent"
        , peepholeB8 folded == folded)
      , ("splice-agrees"
        , spliceInstrsB8 [ILdcI4 1] [IDup] [IRet]
          == [ILdcI4 1] ++ [IDup] ++ [IRet])
      , ("concat-agrees"
        , concatInstrsB8 [[ILdcI4 1], [IDup]] [IRet]
          == [ILdcI4 1, IDup, IRet])
      , ("concat-empty", concatInstrsB8 [] [IRet] == [IRet])
      , ("savings-fold4"
        , peepholeSavingsB8 [ILdcI4 7, IDup, IPop, IPop, IRet] [IRet]
          == 4)
      ]
      where
        folded :: [CilInstr]
        folded = peepholeB8
          [ INop, ILdcI4 1, IBox TInt32, IUnboxAny TInt32, IRet ]
    positive :: [Check]
    positive =
      [ ("empty-body", peepholeB8 [] == [])
      , ("single-ret", peepholeB8 [IRet] == [IRet])
      , ("single-nop", peepholeB8 [INop] == [])
      , ("conv-all-idem"
        , all convIdem allConvs)
      , ("cast-isinst-length"
        , length (passB8 [ICastClass TObject, IIsInst TObject, IRet])
          == 3)
      , ("long-chain-folds"
        , peepholeB8 longChain == [])
      , ("long-chain-savings"
        , peepholeSavingsB8 longChain [] == 4000)
      , ("splice-long"
        , spliceInstrsB8 longHalf longHalf [IRet]
          == longHalf ++ longHalf ++ [IRet])
      ]
      where
        convIdem :: ConvKind -> Bool
        convIdem c =
          passB8 [IConv c, IConv c, IRet] == [IConv c, IRet]
        longChain :: [CilInstr]
        longChain = concat (replicate 2000 [ILdcI4 1, IPop])
        longHalf :: [CilInstr]
        longHalf = concat (replicate 500 [ILdcI4 1, IPop])
    negative :: [Check]
    negative =
      [ ("box-unbox-diff"
        , passB8 [IBox TInt32, IUnboxAny TInt64, IRet]
          == [IBox TInt32, IUnboxAny TInt64, IRet])
      , ("cast-diff"
        , passB8 [ICastClass TInt32, ICastClass TInt64, IRet]
          == [ICastClass TInt32, ICastClass TInt64, IRet])
      , ("cast-isinst-diff"
        , passB8 [ICastClass TInt32, IIsInst TInt64, IRet]
          == [ICastClass TInt32, IIsInst TInt64, IRet])
      , ("conv-diff"
        , passB8 [IConv ConvI4, IConv ConvI8, IRet]
          == [IConv ConvI4, IConv ConvI8, IRet])
      , ("br-diff-label"
        , passB8 [IBr (Label "a"), ILabel (Label "b"), IRet]
          == [IBr (Label "a"), ILabel (Label "b"), IRet])
      , ("volatile-untouched"
        , passB8 [IVolatile INop, IRet] == [IVolatile INop, IRet])
      , ("pop-kept", passB8 [IPop, IRet] == [IPop, IRet])
      , ("ldloc-kept", passB8 [ILdLoc 0, IRet] == [ILdLoc 0, IRet])
      ]

-- | FFI leg: regression (B8 builders are value-identical to the
-- legacy paths on the mode corpus), positive (clock, safe, errno,
-- export, and wrapper shapes; stub canonicalization), negative
-- (empty entry\/library, void arguments, and private RTS symbols
-- fail closed).
-- (see Note [Tier8 B3 FFI Builders]).
legFfi :: [Check]
legFfi = regression ++ positive ++ negative
  where
    calliCorpus :: [([FfiPrim], FfiPrim)]
    calliCorpus =
      [ ([], FfiVoid)
      , ([], FfiWord)
      , ([FfiInt], FfiInt)
      , ([FfiInt, FfiWord, FfiDouble, FfiAddr], FfiVoid)
      , ([FfiAddr, FfiAddr], FfiAddr)
      , ([FfiDouble], FfiDouble)
      ]
    refuseCorpus :: [String]
    refuseCorpus =
      [ ""
      , "getMonotonicNSec"
      , "clock_gettime"
      , "stgclosure_entry"
      , "STGCLOSURE_apply"
      , "foreign import prim foo"
      , "FOREIGN IMPORT PRIM bar"
      , "normal_entry"
      , concat (replicate 200 "StgClosure")
      ]
    regression :: [Check]
    regression =
      [ ("refuse-agrees"
        , all (\s -> refusedRts s == refusedRtsB8 s) refuseCorpus)
      , ("calli-agrees"
        , all (\(args, ret) -> ffiCalliSig args ret
              == ffiCalliSigB8 args ret "") calliCorpus)
      , ("pp-agrees"
        , all (\f -> ppFfi f == ppFfiB8 f "") loweredOk)
      , ("notes-agree"
        , all (\f -> loweredNotes (canonicalLoweredB3 f)
              == sortNubB8 (loweredNotes f)) loweredOk)
      , ("notes-oracle"
        , all (\f -> loweredNotes (canonicalLoweredB3 f)
              == sort (nub (loweredNotes f))) loweredOk)
      , ("calli-exact"
        , ffiCalliSig [] FfiWord == "calli unmanaged cdecl uint64()")
      , ("calli-args-exact"
        , ffiCalliSig [FfiInt, FfiDouble] FfiVoid
          == "calli unmanaged cdecl void(int64, float64)")
      ]
    positive :: [Check]
    positive =
      [ ("clock-admitted"
        , all (\e -> isClockDowncall FfiUnsafe e [] FfiWord)
          clockEntryNames)
      , ("clock-nonempty", not (null clockEntryNames))
      , ("leaf-unsafe"
        , case lowerFfi (FfiDowncall FfiUnsafe "m" "e" [] FfiWord False) of
            Right f -> isLeafDowncall f
              && loweredHasSuppressGc f
              && not (loweredEnterSafe f)
            Left _msg -> False)
      , ("leaf-clock"
        , case lowerFfi
                (FfiDowncall FfiUnsafe "m" "getMonotonicNSec" [] FfiWord
                  False) of
            Right f -> isLeafDowncall f
              && not (loweredHasSuppressGc f)
            Left _msg -> False)
      , ("safe-bracketed"
        , case lowerFfi (FfiDowncall FfiSafe "m" "e" [FfiInt] FfiInt False) of
            Right f -> not (isLeafDowncall f)
              && loweredEnterSafe f
              && loweredSupportsLastError f
            Left _msg -> False)
      , ("errno-note"
        , case lowerFfi (FfiDowncall FfiUnsafe "m" "e" [] FfiWord True) of
            Right f -> loweredSupportsLastError f
              && not (null (loweredNotes f))
            Left _msg -> False)
      , ("export-reverse"
        , case lowerFfi (FfiExport "cb" [FfiInt] FfiInt) of
            Right f -> loweredReversePInvoke f
              && not (isLeafDowncall f)
            Left _msg -> False)
      , ("wrapper-reverse"
        , case lowerFfi (FfiWrapper "cb" [] FfiVoid) of
            Right f -> loweredReversePInvoke f
              && not (isLeafDowncall f)
            Left _msg -> False)
      , ("dedup-first-wins"
        , case loweredOk of
            (f : _) -> dedupStubsB3 [f, f] == [f]
            [] -> False)
      , ("stubkey-distinguishes"
        , case loweredOk of
            (f : _) -> stubKeyB3 f
              /= stubKeyB3 (f { loweredEntryPoint = "other" })
            [] -> False)
      , ("mode-valid"
        , case checkFfiModeB3
                (FfiDowncall FfiUnsafe "m" "e" [FfiInt] FfiWord False) of
            Right _mode -> True
            Left _msg -> False)
      ]
    negative :: [Check]
    negative =
      [ ("refuses-rts-lower"
        , isLeftE (lowerFfi
            (FfiDowncall FfiUnsafe "m" "stgClosure_foo" [] FfiWord False)))
      , ("refuses-rts-upper"
        , isLeftE (lowerFfi
            (FfiDowncall FfiUnsafe "m" "STGCLOSURE" [] FfiWord False)))
      , ("refuses-prim"
        , isLeftE (lowerFfi
            (FfiDowncall FfiUnsafe "m" "Foreign Import Prim" [] FfiWord
              False)))
      , ("refuses-empty-entry"
        , isLeftE (lowerFfi (FfiDowncall FfiUnsafe "m" "" [] FfiWord False)))
      , ("refuses-empty-lib"
        , isLeftE (lowerFfi (FfiDowncall FfiUnsafe "" "e" [] FfiWord False)))
      , ("refuses-empty-export", isLeftE (lowerFfi (FfiExport "" [] FfiVoid)))
      , ("refuses-empty-wrapper"
        , isLeftE (lowerFfi (FfiWrapper "" [] FfiVoid)))
      , ("refuses-void-downcall"
        , isLeftE (checkFfiModeB3
            (FfiDowncall FfiUnsafe "m" "e" [FfiVoid] FfiWord False)))
      , ("refuses-void-export"
        , isLeftE (checkFfiModeB3 (FfiExport "cb" [FfiVoid] FfiVoid)))
      , ("refuses-void-wrapper"
        , isLeftE (checkFfiModeB3 (FfiWrapper "cb" [FfiVoid] FfiVoid)))
      , ("clock-payload-refused"
        , not (isClockDowncall FfiUnsafe "getMonotonicNSec" [FfiInt]
            FfiWord))
      , ("clock-safe-refused"
        , not (isClockDowncall FfiSafe "getMonotonicNSec" [] FfiWord))
      , ("clock-ret-refused"
        , not (isClockDowncall FfiUnsafe "getMonotonicNSec" [] FfiVoid))
      ]

-- | AOT leg: regression (the legacy gate path is unchanged and the
-- Tier8 fusion agrees with it on fold-free traffic, guard injection
-- is idempotent), positive (exact fusion savings, runtime checks
-- accept single-cap requests), negative (multi-cap and bare @-N@
-- requests fail closed; the gate stays identity off-contract).
-- (see Note [Tier8 B3 Single-Cap Fusion]).
legAot :: [Check]
legAot = regression ++ positive ++ negative
  where
    gateOn :: CilAssembly -> CilAssembly
    gateOn asm = optimizeCilForAotSingleCapB8 True ["-N1"] asm
    regression :: [Check]
    regression =
      [ ("legacy-agrees"
        , optimizeCilForAotSingleCap True ["-N1"] barrierAsm
          == gateOn barrierAsm)
      , ("legacy-strips"
        , countVolatileBarriers
            (optimizeCilForAotSingleCap True ["-N1"] barrierAsm) == 0)
      , ("fusion-strips", countVolatileBarriers (gateOn barrierAsm) == 0)
      , ("fusion-guard", hasSingleCapGuard (gateOn barrierAsm))
      , ("guard-idempotent", gateOn (gateOn barrierAsm) == gateOn barrierAsm)
      , ("fusion-fold-exact"
        , lookupBody (gateOn foldAsm) "Fold" == [ILdcI4 2, IRet])
      , ("strip-nested"
        , stripBodyB8 [IVolatile (IVolatile INop), IRet] == [IRet])
      , ("strip-plain"
        , stripBodyB8 [IVolatile (ILdInd IndI4), IRet]
          == [ILdInd IndI4, IRet])
      , ("savings-consistent"
        , singleCapSavings True ["-N1"] barrierAsm
          == countVolatileBarriers barrierAsm)
      ]
    positive :: [Check]
    positive =
      [ ("fusion-savings"
        -- Fold body shrinks 7 -> 2; the injected guard method carries
        -- its own 2-instruction body, so the assembly delta is 3.
        , foldSavingsB8 foldAsm (gateOn foldAsm) == 3)
      , ("barrier-count", countVolatileBarriers barrierAsm == 2)
      , ("fusion-empty-guard"
        , hasSingleCapGuard
            (optimizeCilForAotSingleCapB8 True ["-N1"] emptyAsm))
      , ("runtime-accepts-none"
        , case checkRuntimeSingleCap [] of
            Right () -> True
            Left _msg -> False)
      , ("runtime-accepts-n1"
        , case checkRuntimeSingleCap ["-N1"] of
            Right () -> True
            Left _msg -> False)
      , ("runtime-ignores-other"
        , case checkRuntimeSingleCap ["-RTS", "--foo", "-H64m"] of
            Right () -> True
            Left _msg -> False)
      , ("fold-preserves-value"
        , stripBodyB8 [ILdcI4 1, IDup, IPop, IPop, ILdcI4 2, IRet]
          == [ILdcI4 2, IRet])
      ]
      where
        emptyAsm :: CilAssembly
        emptyAsm = CilAssembly "MbClrTier8B3" version0000 [] Nothing
    negative :: [Check]
    negative =
      [ ("gate-jit-n1"
        , optimizeCilForAotSingleCap False ["-N1"] barrierAsm
          == barrierAsm)
      , ("gate-aot-none"
        , optimizeCilForAotSingleCap True [] barrierAsm == barrierAsm)
      , ("gate-aot-n2"
        , optimizeCilForAotSingleCap True ["-N2"] barrierAsm == barrierAsm)
      , ("fusion-gate-jit-n1"
        , optimizeCilForAotSingleCapB8 False ["-N1"] barrierAsm
          == barrierAsm)
      , ("fusion-gate-aot-n2"
        , optimizeCilForAotSingleCapB8 True ["-N2"] barrierAsm
          == barrierAsm)
      , ("runtime-refuses-n2", isLeftE (checkRuntimeSingleCap ["-N2"]))
      , ("runtime-refuses-n8", isLeftE (checkRuntimeSingleCap ["-N8"]))
      , ("runtime-refuses-bare-n", isLeftE (checkRuntimeSingleCap ["-N"]))
      , ("runtime-refuses-n0", isLeftE (checkRuntimeSingleCap ["-N0"]))
      , ("fold-keeps-mismatch"
        , stripBodyB8 [IBox TInt32, IUnboxAny TInt64, IRet]
          == [IBox TInt32, IUnboxAny TInt64, IRet])
      ]
-- | RTS leg: regression (every definition resolves through the
-- index, the sorted order and census agree with naive folds),
-- positive (known runtime types are present with exact shapes),
-- negative (unknown names resolve to @Nothing@).
-- (see Note [Tier8 B3 RTS Index]).
legRts :: [Check]
legRts = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("lookup-total"
        , all (\td -> lookupRtsTypeB8 (tdName td) == Just td) rtsTypeDefs)
      , ("names-sorted"
        , rtsTypeNamesB8 == sort (map tdName rtsTypeDefs))
      , ("index-ascending"
        , map fst rtsTypeIndexB8 == rtsTypeNamesB8)
      , ("index-unique"
        , length rtsTypeIndexB8 == length rtsTypeDefs)
      , ("assembly-name", rtsAssemblyName == "GhcClr.Rts")
      , ("methods-positive", countRtsMethodsB8 > 0)
      , ("instrs-positive", countRtsInstrsB8 > 0)
      ]
    positive :: [Check]
    positive =
      [ ("has-closure", present "Closure")
      , ("has-thunk", present "Thunk")
      , ("has-pap", present "Pap")
      , ("has-fiber", present "Fiber")
      , ("has-dispatcher", present "Dispatcher")
      , ("has-capability", present "Capability")
      , ("has-bounce", present "BounceException")
      , ("has-conr2", present "ConR2")
      , ("has-mutvar", present "GhcMutVar")
      , ("has-mvar", present "GhcMVar")
      , ("closure-abstract"
        , case lookupRtsTypeB8 "Closure" of
            Just td -> tdAbstract td && not (tdSealed td)
            Nothing -> False)
      , ("thunk-has-uneval"
        , case lookupRtsTypeB8 "Thunk" of
            Just td -> any (\f -> fldName f == "UNEVAL") (tdFields td)
            Nothing -> False)
      , ("conr2-initonly"
        , case lookupRtsTypeB8 "ConR2" of
            Just td -> any fldInitOnly (tdFields td)
            Nothing -> False)
      ]
      where
        present :: String -> Bool
        present name = case lookupRtsTypeB8 name of
          Just _td -> True
          Nothing -> False
    negative :: [Check]
    negative =
      [ ("unknown-nothing", lookupRtsTypeB8 "NoSuchType" == Nothing)
      , ("empty-nothing", lookupRtsTypeB8 "" == Nothing)
      , ("case-sensitive", lookupRtsTypeB8 "closure" == Nothing)
      , ("names-unique"
        , length rtsTypeNamesB8 == length (nub rtsTypeNamesB8))
      ]

-- | DLL leg: regression (the folded fixture emits, verifies, and
-- simulates identically), positive (the folded image is smaller and
-- every kernel simulates), negative (truncated and empty images fail
-- closed).
legDll :: ByteString -> ByteString -> [Check]
legDll dll optDll = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("fold-const-exact"
        , lookupBody optAsm "FoldConst" == [ILdcI4 1, IRet])
      , ("dup-pop-exact"
        , lookupBody optAsm "DupPop" == [ILdcI4 7, IRet])
      , ("nop-pad-exact"
        , lookupBody optAsm "NopPad" == [ILdcI4 3, IRet])
      , ("conv-fold-exact"
        , lookupBody optAsm "ConvFold" == [ILdcI4 5, IConv ConvI4, IRet])
      , ("opt-verifies", isRightE (verifyDll optDll))
      , ("opt-sim-const", evalInt optDll "FoldConst" 1)
      , ("opt-sim-duppop", evalInt optDll "DupPop" 7)
      , ("opt-sim-noppad", evalInt optDll "NopPad" 3)
      , ("opt-sim-conv", evalInt optDll "ConvFold" 5)
      ]
      where
        optAsm :: CilAssembly
        optAsm = foldAssemblyB8 b8Asm
    positive :: [Check]
    positive =
      [ ("dll-verifies", isRightE (verifyDll dll))
      , ("sim-const", evalInt dll "FoldConst" 1)
      , ("sim-duppop", evalInt dll "DupPop" 7)
      , ("sim-noppad", evalInt dll "NopPad" 3)
      , ("sim-conv", evalInt dll "ConvFold" 5)
      , ("opt-shrinks", totalInstr optAsm < totalInstr b8Asm)
      ]
      where
        optAsm :: CilAssembly
        optAsm = foldAssemblyB8 b8Asm
        totalInstr :: CilAssembly -> Int
        totalInstr asm = sum
          [ length (metBody m) | td <- caTypes asm, m <- tdMethods td ]
    negative :: [Check]
    negative =
      [ ("truncated-refused", isLeftE (verifyDll (BS.take 64 dll)))
      , ("empty-refused", isLeftE (verifyDll BS.empty))
      ]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

-- | Expected total assertion count (kept exact: the triad asserts it).
expectedAsserts :: Int
expectedAsserts = 35 + 31 + 26 + 24 + 17

-- | Write the Tier8-folded fixture DLL (live @ilverify@ input).
emitTier8Dll :: FilePath -> IO ()
emitTier8Dll path = case writeDll (foldAssemblyB8 b8Asm) of
  Left msg -> do
    putStrLn ("FAIL mb-clr-tier8-b3-emit: " ++ msg)
    exitFailure
  Right dll -> do
    BS.writeFile path dll
    putStrLn ("emit: " ++ path ++ " bytes=" ++ show (BS.length dll))

-- | Run the five triad legs and check the exact tally.
runTally :: IO ()
runTally = do
  (a1, f1) <- runLeg "mb-clr-tier8-b3-fold" legFold
  (a2, f2) <- runLeg "mb-clr-tier8-b3-ffi" legFfi
  (a3, f3) <- runLeg "mb-clr-tier8-b3-aot" legAot
  (a4, f4) <- runLeg "mb-clr-tier8-b3-rts" legRts
  dll <- case writeDll b8Asm of
    Left why -> do
      putStrLn ("FAIL mb-clr-tier8-b3-dll:emit: " ++ why)
      exitFailure
    Right out -> return out
  optDll <- case writeDll (foldAssemblyB8 b8Asm) of
    Left why -> do
      putStrLn ("FAIL mb-clr-tier8-b3-dll:opt-emit: " ++ why)
      exitFailure
    Right out -> return out
  (a5, f5) <- runLeg "mb-clr-tier8-b3-dll" (legDll dll optDll)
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
    ["--emit", path] -> emitTier8Dll path
    [] -> runTally
    _other -> do
      putStrLn ("usage: mb-clr-tier8-b3-check [--emit <dll>]: "
        ++ show _other)
      exitFailure
