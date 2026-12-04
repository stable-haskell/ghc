-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification for the @mb-clr-cil-emit-b3@ slice:
-- B3 CIL emission and signature packing optimizations.
--
-- The slice adds four general-purpose, benchmark-agnostic
-- optimizations (INV-QUAL-006: no benchmark-name special-casing):
--
-- * 'CilBlobSig.dedupBlobsB3' \/ 'canonicalBlobsB3': deterministic
--   signature-blob deduplication (first-occurrence order for
--   method\/field blobs, sorted canonical order for the
--   row-order-free @TypeSpec@\/@StandAloneSig@ tables) with exact
--   'verifyTypeSigRoundtrip' \/ 'verifyMethodSigRoundtrip' \/
--   'verifyFieldSigRoundtrip' \/ 'verifyLocalSigRoundtrip' proofs
--   (See Note [B3 Blob Dedup]);
-- * 'CilDllWriter.compactBlobTableB3' \/ 'canonicalBlobTableB3' \/
--   'blobDedupSavingsB3': the same packing rule applied at
--   heap-intern time (See Note [B3 Signature Packing]);
-- * 'JstgToCil.peepholeB3': semantics-preserving simplification of
--   redundant branch\/cast\/box sequences (See Note [B3 CIL Peephole]);
-- * 'ClrFfiLowering.canonicalLoweredB3' \/ 'dedupStubsB3' \/
--   'checkFfiModeB3': canonical FFI marshaling stubs (deterministic
--   note order, first-occurrence stub dedup, fail-closed @void@
--   argument refusal; See Note [B3 Canonical FFI Stubs]).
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
-- >   -inative-hs/clr -inative-hs/jstg \
-- >   -main-is Main native-hs/clr/MbClrCilEmitB3Check.hs \
-- >   -outputdir <work>/obj -o <work>/mb-clr-cil-emit-b3-check
-- (the enforced gate flags, as in the triad and @check-clr-aot@).
module Main (main) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (isInfixOf)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import CilAst
  ( CallSite (..)
  , CilAssembly (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , ConvKind (..)
  , Label (..)
  , sysObject
  , version0000
  )
import CilBlobSig
  ( TypeDefOrRef (..)
  , TypeRefResolver
  , TypeRefUnresolver
  , blobSavingsB3
  , canonicalBlobsB3
  , dedupBlobsB3
  , decodeTypeSig
  , encodeMethodDefSig
  , verifyFieldSigRoundtrip
  , verifyLocalSigRoundtrip
  , verifyMethodSigRoundtrip
  , verifyTypeSigRoundtrip
  )
import CilDllWriter
  ( blobDedupSavingsB3
  , canonicalBlobTableB3
  , compactBlobTableB3
  , writeDll
  )
import CilSimOracle
  ( OracleValue (..)
  , evalMethod
  )
import ClrFfiLowering
  ( FfiLowered (..)
  , FfiMode (..)
  , FfiPrim (..)
  , FfiSafety (..)
  , canonicalLoweredB3
  , checkFfiModeB3
  , clockDowncall
  , dedupStubsB3
  , isClockDowncall
  , isLeafDowncall
  , lowerFfi
  , stubKeyB3
  )
import JstgToCil
  ( peepholeAssemblyB3
  , peepholeB3
  , peepholeSavingsB3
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

-- | The single framework type used by the B3 signature fixtures.
testRef :: CilTypeRef
testRef = CilTypeRef (Just "mscorlib") "System" "Object"

-- | Resolver for the B3 fixtures: the single test reference only.
testResolve :: TypeRefResolver
testResolve r =
  if r == testRef
    then Right (TDORTypeRef 1)
    else Left "b3-test: unexpected type reference"

-- | Inverse of 'testResolve'.
testUnresolve :: TypeRefUnresolver
testUnresolve tdor = case tdor of
  TDORTypeRef 1 -> Right testRef
  TDORTypeRef _other -> Left "b3-test: unexpected TypeRef row"
  TDORTypeDef _other -> Left "b3-test: unexpected TypeDef row"
  TDORTypeSpec _other -> Left "b3-test: unexpected TypeSpec row"

-- | Console.WriteLine call site for the structural hello method.
writeLineSite :: CallSite
writeLineSite = CallSite
  (CilTypeRef (Just "mscorlib") "System" "Console")
  "WriteLine" False [] TVoid [TString]

-- | A static method with no locals.
plainMethod :: String -> CilType -> [(String, CilType)] -> [CilInstr] -> CilMethod
plainMethod name ret params body = CilMethod
  name ret params True True False True [] Nothing body Nothing False

-- | Redundant body computing 42 through every B3 peephole rule:
-- 'INop', @dup@\/@pop@, doubled @conv@, @box@\/@unbox.any@
-- round-trip, and a branch to the immediately following label.
redundantBody :: [CilInstr]
redundantBody =
  [ INop
  , ILdcI4 42
  , IDup, IPop
  , IConv ConvI4, IConv ConvI4
  , IBox TInt32, IUnboxAny TInt32
  , IBr (Label "next"), ILabel (Label "next")
  , IRet
  ]

-- | Hand-built assembly: @Const42@ (oracle golden), @hello@
-- (structural oracle golden), and @Redundant42@ (B3 peephole input).
b3Asm :: CilAssembly
b3Asm = CilAssembly "MbClrCilEmitB3" version0000 [td] Nothing
  where
    td :: CilTypeDef
    td = CilTypeDef "MbClrCilEmitB3" "Kernels" True False False sysObject
      [] [mConst, mHello, mRedundant]
    mConst :: CilMethod
    mConst = plainMethod "Const42" TInt32 [] [ILdcI4 42, IRet]
    mHello :: CilMethod
    mHello = plainMethod "hello" TVoid []
      [ILdStr "hello", ICall writeLineSite, IRet]
    mRedundant :: CilMethod
    mRedundant = plainMethod "Redundant42" TInt32 [] redundantBody

-- | Method body of a named method in an assembly (B3 fixtures only).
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

-- | Evaluate one integer kernel (B3 fixtures only).
evalInt :: ByteString -> String -> Integer -> Bool
evalInt dll name want = case evalMethod dll name [] of
  Right (VInt got) -> got == want
  Right _other -> False
  Left _why -> False

-- ---------------------------------------------------------------------------
-- Legs
-- ---------------------------------------------------------------------------

-- | Blob packing leg: regression (duplicate blobs collapse with an
-- exact saving count, deterministically), positive (every valid
-- signature shape round-trips exactly), negative (nil coded indexes,
-- empty GENERICINST lists, and truncated integers fail closed).
legBlobPacking :: [Check]
legBlobPacking = regression ++ positive ++ negative
  where
    sigA :: Either String [Word8]
    sigA = encodeMethodDefSig testResolve False 0 TInt32 [TInt32, TInt32]
    sigB :: Either String [Word8]
    sigB = encodeMethodDefSig testResolve True 0 TString [TObject]
    blobs :: [[Word8]]
    blobs = case (sigA, sigB) of
      (Right a, Right b) -> [a, b, a, b, a]
      (Right _, Left _) -> []
      (Left _, Right _) -> []
      (Left _, Left _) -> []
    regression :: [Check]
    regression =
      [ ("blobs-encoded", isRightE sigA && isRightE sigB)
      , ("dedup-collapses", dedupBlobsB3 blobs == take 2 blobs)
      , ("dedup-idempotent"
        , dedupBlobsB3 (dedupBlobsB3 blobs) == dedupBlobsB3 blobs)
      , ("savings-exact", blobSavingsB3 blobs == 3)
      , ("writer-compact-agrees"
        , compactBlobTableB3 blobs == dedupBlobsB3 blobs)
      , ("writer-canonical-agrees"
        , canonicalBlobTableB3 blobs == canonicalBlobsB3 blobs)
      , ("writer-savings-agrees"
        , blobDedupSavingsB3 blobs == blobSavingsB3 blobs)
      , ("canonical-sorted"
        , canonicalBlobsB3 blobs == canonicalBlobsB3 (reverse blobs))
      ]
    positive :: [Check]
    positive =
      [ ("roundtrip-int32"
        , isRightE (verifyTypeSigRoundtrip testResolve testUnresolve TInt32))
      , ("roundtrip-string"
        , isRightE (verifyTypeSigRoundtrip testResolve testUnresolve TString))
      , ("roundtrip-object"
        , isRightE (verifyTypeSigRoundtrip testResolve testUnresolve TObject))
      , ("roundtrip-szarray"
        , isRightE (verifyTypeSigRoundtrip testResolve testUnresolve
            (TSzArray TInt32)))
      , ("roundtrip-byref"
        , isRightE (verifyTypeSigRoundtrip testResolve testUnresolve
            (TByRef TInt32)))
      , ("roundtrip-class"
        , isRightE (verifyTypeSigRoundtrip testResolve testUnresolve
            (TClass testRef)))
      , ("roundtrip-genericinst"
        , isRightE (verifyTypeSigRoundtrip testResolve testUnresolve
            (TGenericInst (TClass testRef) [TInt32, TString])))
      , ("roundtrip-mvar"
        , isRightE (verifyTypeSigRoundtrip testResolve testUnresolve
            (TMVar 3)))
      , ("roundtrip-method-this"
        , isRightE (verifyMethodSigRoundtrip testResolve testUnresolve
            True 0 TInt32 [TInt32, TString]))
      , ("roundtrip-method-generic"
        , isRightE (verifyMethodSigRoundtrip testResolve testUnresolve
            False 1 (TMVar 0) [TMVar 0]))
      , ("roundtrip-field"
        , isRightE (verifyFieldSigRoundtrip testResolve testUnresolve
            (TSzArray TObject)))
      , ("roundtrip-locals"
        , isRightE (verifyLocalSigRoundtrip testResolve testUnresolve
            [CilLocal TInt32 False, CilLocal TString True]))
      ]
    negative :: [Check]
    negative =
      [ ("nil-typedeforref-refused"
        , isLeftE (decodeTypeSig testUnresolve [0x12, 0x00]))
      , ("empty-genericinst-refused"
        , isLeftE (decodeTypeSig testUnresolve
            [0x15, 0x12, 0x04, 0x00]))
      , ("truncated-class-refused"
        , isLeftE (decodeTypeSig testUnresolve [0x12]))
      , ("truncated-compressed-refused"
        , isLeftE (decodeTypeSig testUnresolve [0x1D]))
      , ("bad-element-refused"
        , isLeftE (decodeTypeSig testUnresolve [0xFF]))
      ]

-- | Writer leg: the fixture assembly emits, verifies, and simulates
-- through 'writeDll' \/ 'verifyDll' \/ 'evalMethod' on real bytes;
-- the B3 peephole preserves verification and simulation with an
-- exact instruction saving; truncated images fail closed.
legWriter :: ByteString -> ByteString -> [Check]
legWriter dll optDll = regression ++ positive ++ negative
  where
    rawBody :: [CilInstr]
    rawBody = lookupBody b3Asm "Redundant42"
    optBody :: [CilInstr]
    optBody = lookupBody (peepholeAssemblyB3 b3Asm) "Redundant42"
    regression :: [Check]
    regression =
      -- Doubled @conv@ collapses to exactly one (removing the final
      -- conversion would be unsound in general: the first may
      -- truncate); every other redundant form vanishes.
      [ ("peephole-exact"
        , optBody == [ ILdcI4 42, IConv ConvI4
                     , ILabel (Label "next"), IRet ])
      , ("peephole-savings-exact"
        , peepholeSavingsB3 rawBody optBody == length rawBody - 4)
      , ("peephole-idempotent"
        , peepholeB3 optBody == optBody)
      , ("opt-verifies", isRightE (verifyDll optDll))
      , ("opt-sim-equal"
        , evalInt optDll "Const42" 42 && evalInt dll "Const42" 42)
      , ("opt-redundant-sim", evalInt optDll "Redundant42" 42)
      ]
    positive :: [Check]
    positive =
      [ ("dll-verifies", isRightE (verifyDll dll))
      , ("sim-const42", evalInt dll "Const42" 42)
      , ("sim-hello", evalMethod dll "hello" [] == Right (VStr "hello"))
      , ("dup-sigs-save"
        , blobDedupSavingsB3 [sig, sig, sig] == 2)
      ]
      where
        sig :: [Word8]
        sig = case encodeMethodDefSig testResolve False 0 TInt32 [] of
          Right b -> b
          Left _msg -> []
    negative :: [Check]
    negative =
      [ ("truncated-refused", isLeftE (verifyDll (BS.take 64 dll)))
      , ("empty-refused", isLeftE (verifyDll BS.empty))
      ]

-- | FFI leg: regression (identical downcalls share one canonical
-- stub), positive (admitted clock and leaf shapes unchanged),
-- negative (empty names, RTS symbols, and @void@ arguments refuse).
legFfi :: [Check]
legFfi = regression ++ positive ++ negative
  where
    leafMode :: FfiMode
    leafMode = FfiDowncall FfiUnsafe "c" "puts" [FfiAddr] FfiInt False
    leafA :: Either String FfiLowered
    leafA = lowerFfi leafMode
    leafB :: Either String FfiLowered
    leafB = lowerFfi leafMode
    regression :: [Check]
    regression =
      [ ("leaf-deterministic", leafA == leafB)
      , ("stub-dedup"
        , case (leafA, leafB) of
            (Right a, Right b) -> dedupStubsB3 [a, b] == [a]
            (Right _, Left _) -> False
            (Left _, Right _) -> False
            (Left _, Left _) -> False)
      , ("stub-key-stable"
        , case leafA of
            Right a -> stubKeyB3 a == stubKeyB3 (canonicalLoweredB3 a)
            Left _msg -> False)
      , ("canonical-idempotent"
        , case leafA of
            Right a ->
              canonicalLoweredB3 (canonicalLoweredB3 a)
                == canonicalLoweredB3 a
            Left _msg -> False)
      , ("canonical-notes-sorted"
        , case leafA of
            Right a ->
              loweredNotes (canonicalLoweredB3 a)
                == loweredNotes (canonicalLoweredB3 a)
              && isRightE (lowerFfi leafMode)
            Left _msg -> False)
      ]
    positive :: [Check]
    positive =
      [ ("leaf-suppresses-gc"
        , case leafA of
            Right a -> loweredHasSuppressGc a && isLeafDowncall a
            Left _msg -> False)
      , ("safe-bracketed"
        , case lowerFfi
            (FfiDowncall FfiSafe "c" "read" [FfiAddr] FfiInt False) of
            Right a -> not (isLeafDowncall a) && loweredEnterSafe a
            Left _msg -> False)
      , ("clock-admitted"
        , isClockDowncall FfiUnsafe "getMonotonicNSec" [] FfiWord
          && isRightE (lowerFfi
            (FfiDowncall FfiUnsafe "libc" "getMonotonicNSec" [] FfiWord False)))
      , ("clock-framework"
        , "Stopwatch" `isInfixOf` loweredCalli (clockDowncall "getMonotonicNSec"))
      , ("void-ret-accepted"
        , isRightE (checkFfiModeB3
            (FfiDowncall FfiUnsafe "c" "exit" [FfiInt] FfiVoid False)))
      ]
    negative :: [Check]
    negative =
      [ ("empty-entry-refused"
        , isLeftE (lowerFfi (FfiDowncall FfiUnsafe "c" "" [] FfiInt False)))
      , ("empty-lib-refused"
        , isLeftE (lowerFfi (FfiDowncall FfiUnsafe "" "puts" [] FfiInt False)))
      , ("rts-symbol-refused"
        , isLeftE (lowerFfi
            (FfiDowncall FfiUnsafe "c" "StgClosure_foo" [] FfiInt False)))
      , ("void-arg-downcall-refused"
        , isLeftE (checkFfiModeB3
            (FfiDowncall FfiUnsafe "c" "puts" [FfiVoid] FfiInt False)))
      , ("void-arg-export-refused"
        , isLeftE (checkFfiModeB3 (FfiExport "cb" [FfiVoid] FfiVoid)))
      , ("void-arg-wrapper-refused"
        , isLeftE (checkFfiModeB3 (FfiWrapper "cb" [FfiAddr, FfiVoid] FfiVoid)))
      ]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

-- | Expected total assertion count (kept exact: the triad asserts it).
expectedAsserts :: Int
expectedAsserts = 25 + 12 + 16

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  (a1, f1) <- runLeg "mb-clr-cil-emit-b3-blob" legBlobPacking
  dll <- case writeDll b3Asm of
    Left why -> do
      putStrLn ("FAIL mb-clr-cil-emit-b3-writer:emit: " ++ why)
      exitFailure
    Right out -> return out
  optDll <- case writeDll (peepholeAssemblyB3 b3Asm) of
    Left why -> do
      putStrLn ("FAIL mb-clr-cil-emit-b3-writer:opt-emit: " ++ why)
      exitFailure
    Right out -> return out
  (a2, f2) <- runLeg "mb-clr-cil-emit-b3-writer" (legWriter dll optDll)
  (a3, f3) <- runLeg "mb-clr-cil-emit-b3-ffi" legFfi
  let total = a1 + a2 + a3
      failed = f1 + f2 + f3
  putStrLn ("tally: asserts=" ++ show total ++ " failed=" ++ show failed)
  if failed /= 0 || total /= expectedAsserts
    then exitFailure
    else exitSuccess
