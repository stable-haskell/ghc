-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification for the @mb-clr-tier6-b3@ slice:
-- CIL/PE emission and FFI lowering hardening.
--
-- The legs (each prints @PASS@\/@FAIL@; the binary exits nonzero on
-- any @FAIL@):
--
-- * @mb-clr-tier6-b3-determinism@: a joint assembly (two managed
--   methods sharing one signature, one blittable P\/Invoke leaf, one
--   @UnmanagedCallersOnly@ stub) emits byte-identically twice, the
--   default-policy encoder agrees with 'writeDll' byte-for-byte, the
--   AnyCPU flavor is deterministic too, and 'verifyDll' accepts every
--   image.
-- * @mb-clr-tier6-b3-ffi@: the shared marshalling map
--   ('ffiPrimCil'), the shared @calli@ rendering ('ffiCalliSig'),
--   and the leaf predicate ('isLeafDowncall') pin the positive
--   goldens; empty entry points, empty downcall libraries, and
--   private GHC RTS symbols refuse fail-closed.
-- * @mb-clr-tier6-b3-blob@: signature round-trips (including a
--   generic instantiation) decode back identically; the degenerate
--   zero-argument @GENERICINST@, truncated integers, and empty
--   generic encodings refuse fail-closed.
-- * @mb-clr-tier6-b3-corrupt@: truncated, empty, and garbage inputs
--   are refused by 'verifyDll'.
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \
-- >   -Wincomplete-record-updates -Widentities -Wredundant-constraints \
-- >   -Wmissing-export-lists -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -inative-hs/clr \
-- >   -main-is Main native-hs/clr/MbClrTier6B3Check.hs \
-- >   -outputdir <work>/obj -o <work>/mb-clr-tier6-b3-check
module Main (main) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Control.Exception (SomeException, try)
import Data.List (isInfixOf)
import Data.Word (Word32, Word8)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import CilAst
  ( CilAssembly (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilPInvoke (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , sysObject
  , version0000
  )
import CilDllWriter
  ( PeFlavor (..)
  , defaultClrHostFfiPolicy
  , pinvokeFlagsCdecl
  , writeDll
  , writeDllAnyCpu
  , writeDllWithPolicy
  )
import PeCliVerifier (verifyDll)
import CilBlobSig
  ( TypeDefOrRef (..)
  , decodeCompressedUInt
  , decodeMethodDefSig
  , decodeTypeSig
  , encodeCompressedUInt
  , encodeMethodDefSig
  , encodeTypeSig
  )
import ClrFfiLowering
  ( FfiLowered (..)
  , FfiMode (..)
  , FfiPrim (..)
  , FfiSafety (..)
  , ffiCalliSig
  , ffiPrimCil
  , isLeafDowncall
  , lowerFfi
  )

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Leg outcome.
data Status = Pass | Fail deriving (Eq, Show)

-- | Run one leg, printing its verdict line plus evidence; exceptions
-- become @FAIL@ with the message.
runLeg :: String -> IO Status -> IO Status
runLeg name act = do
  outcome <- try act
  case outcome of
    Left err -> do
      report Fail name ("exception: " ++ show (err :: SomeException))
      return Fail
    Right st -> return st

-- | Print one verdict line.
report :: Status -> String -> String -> IO ()
report st name evidence =
  putStrLn (show st ++ ": " ++ name ++ " -- " ++ evidence)

pass :: String -> String -> IO Status
pass name evidence = do
  report Pass name evidence
  return Pass

failLeg :: String -> String -> IO Status
failLeg name evidence = do
  report Fail name evidence
  return Fail

-- ---------------------------------------------------------------------------
-- Joint B3 assembly: duplicated signatures, a P/Invoke leaf, a UCO stub
-- ---------------------------------------------------------------------------

-- | Managed identity over @int64@: @dupA@ and @dupB@ share one
-- signature blob, exercising the writer's up-front signature
-- deduplication.
dupMethod :: String -> CilMethod
dupMethod name = CilMethod
  { metName = name
  , metReturn = TInt64
  , metParams = [("x", TInt64)]
  , metStatic = True
  , metPublic = True
  , metVirtual = False
  , metInitLocals = False
  , metLocals = []
  , metMaxStack = Nothing
  , metBody = [ILdArg 0, IRet]
  , metPInvoke = Nothing
  , metUnmanagedCallersOnly = False
  }

-- | Blittable unmanaged-leaf downcall: @int32 puts(native int)@.
-- Every parameter and the result are blittable, so the writer must
-- attach @SuppressGCTransitionAttribute@.
pinvokeMethod :: CilMethod
pinvokeMethod = CilMethod
  { metName = "puts"
  , metReturn = TInt32
  , metParams = [("s", TNativeInt)]
  , metStatic = True
  , metPublic = True
  , metVirtual = False
  , metInitLocals = False
  , metLocals = []
  , metMaxStack = Nothing
  , metBody = []
  , metPInvoke = Just (CilPInvoke "libc" "puts" pinvokeFlagsCdecl)
  , metUnmanagedCallersOnly = False
  }

-- | Managed reverse-P/Invoke stub callable from native code.
ucoMethod :: CilMethod
ucoMethod = CilMethod
  { metName = "cb"
  , metReturn = TVoid
  , metParams = []
  , metStatic = True
  , metPublic = True
  , metVirtual = False
  , metInitLocals = False
  , metLocals = []
  , metMaxStack = Nothing
  , metBody = [IRet]
  , metPInvoke = Nothing
  , metUnmanagedCallersOnly = True
  }

-- | The joint assembly: duplicated managed signatures plus one leaf
-- downcall plus one reverse stub.
b3Assembly :: CilAssembly
b3Assembly = CilAssembly
  { caName = "B3Check"
  , caVersion = version0000
  , caTypes =
      [ CilTypeDef
          { tdNamespace = "B3"
          , tdName = "Leaf"
          , tdPublic = True
          , tdSealed = False
          , tdAbstract = False
          , tdExtends = sysObject
          , tdFields = []
          , tdMethods = [dupMethod "dupA", dupMethod "dupB"
                        , pinvokeMethod, ucoMethod]
          }
      ]
  , caEntryPoint = Nothing
  }

-- ---------------------------------------------------------------------------
-- Determinism leg
-- ---------------------------------------------------------------------------

-- | Emit, re-emit, compare policies and flavors, verify every image.
legDeterminism :: IO Status
legDeterminism = case emitAll of
  Left why -> failLeg "mb-clr-tier6-b3-determinism" why
  Right evidence -> pass "mb-clr-tier6-b3-determinism" evidence
  where
    emitAll :: Either String String
    emitAll = do
      dll1 <- writeDll b3Assembly
      dll2 <- writeDll b3Assembly
      if dll1 /= dll2 then Left "re-emit diverged" else Right ()
      dllPolicy <- writeDllWithPolicy Pe64 defaultClrHostFfiPolicy b3Assembly
      if dllPolicy /= dll1
        then Left "default policy diverged from writeDll"
        else Right ()
      dllAny1 <- writeDllAnyCpu b3Assembly
      dllAny2 <- writeDllAnyCpu b3Assembly
      if dllAny1 /= dllAny2
        then Left "anycpu re-emit diverged"
        else Right ()
      case verifyDll dll1 of
        Left why -> Left ("verify: " ++ why)
        Right _ -> Right ()
      case verifyDll dllAny1 of
        Left why -> Left ("anycpu verify: " ++ why)
        Right _ -> Right ()
      Right ("bytes=" ++ show (BS.length dll1)
        ++ " anycpuBytes=" ++ show (BS.length dllAny1))

-- ---------------------------------------------------------------------------
-- FFI leg
-- ---------------------------------------------------------------------------

-- | Expect a successful lowering satisfying a predicate.
expectLower :: String -> FfiMode -> (FfiLowered -> Bool) -> Either String ()
expectLower label mode want = case lowerFfi mode of
  Left why -> Left (label ++ " refused: " ++ why)
  Right f -> if want f
    then Right ()
    else Left (label ++ " predicate failed: " ++ show f)

-- | Expect a fail-closed refusal mentioning a fragment.
expectRefusal :: String -> FfiMode -> String -> Either String ()
expectRefusal label mode frag = case lowerFfi mode of
  Right f -> Left (label ++ " unexpectedly lowered: " ++ show f)
  Left why
    | frag `isInfixOf` why -> Right ()
    | otherwise -> Left (label ++ " misrefused: " ++ why)

-- | Positive FFI goldens plus fail-closed refusals.
legFfi :: IO Status
legFfi = case ffiChecks of
  Left why -> failLeg "mb-clr-tier6-b3-ffi" why
  Right n -> pass "mb-clr-tier6-b3-ffi" ("checks=" ++ show n)
  where
    ffiChecks :: Either String Int
    ffiChecks = do
      checkPrimTable
      checkCalliSig
      expectLower "unsafe-leaf"
        (FfiDowncall FfiUnsafe "m" "abs" [FfiInt] FfiInt False)
        (\f -> loweredHasSuppressGc f && isLeafDowncall f
          && loweredCalli f == ffiCalliSig [FfiInt] FfiInt)
      expectLower "safe-bracketed"
        (FfiDowncall FfiSafe "m" "read" [FfiInt] FfiInt False)
        (\f -> loweredEnterSafe f && not (isLeafDowncall f)
          && loweredSupportsLastError f)
      expectLower "errno-leaf"
        (FfiDowncall FfiUnsafe "libc" "open" [FfiAddr, FfiInt] FfiInt True)
        (\f -> loweredSupportsLastError f && not (isLeafDowncall f)
          && any ("errno" `isInfixOf`) (loweredNotes f))
      expectLower "clock-leaf"
        (FfiDowncall FfiUnsafe "base" "getMonotonicNSec" [] FfiWord False)
        (\f -> isLeafDowncall f && "Stopwatch" `isInfixOf` loweredCalli f
          && not (loweredHasSuppressGc f))
      expectLower "export-stub"
        (FfiExport "hs_cb" [FfiInt] FfiInt)
        (\f -> loweredReversePInvoke f && not (isLeafDowncall f))
      expectLower "wrapper-stub"
        (FfiWrapper "mk_cb" [FfiInt] FfiAddr)
        (\f -> loweredReversePInvoke f && not (isLeafDowncall f)
          && "FunPtr" `isInfixOf` loweredCalli f)
      expectRefusal "empty-entry-downcall"
        (FfiDowncall FfiUnsafe "m" "" [FfiInt] FfiInt False)
        "refuses empty FFI entry point"
      expectRefusal "empty-lib-downcall"
        (FfiDowncall FfiUnsafe "" "puts" [FfiAddr] FfiInt False)
        "refuses empty FFI library"
      expectRefusal "empty-entry-export"
        (FfiExport "" [FfiInt] FfiInt)
        "refuses empty FFI entry point"
      expectRefusal "empty-entry-wrapper"
        (FfiWrapper "" [FfiInt] FfiAddr)
        "refuses empty FFI entry point"
      expectRefusal "rts-downcall"
        (FfiDowncall FfiUnsafe "rts" "StgClosure_apply" [FfiAddr] FfiAddr False)
        "refuses private GHC RTS symbol"
      expectRefusal "rts-export"
        (FfiExport "StgClosure_run" [] FfiVoid)
        "refuses private GHC RTS symbol"
      case lowerFfi (FfiDowncall FfiUnsafe "libc" "clock_gettime"
                      [FfiInt, FfiAddr] FfiInt False) of
        Left why -> Left ("clock-payload refused: " ++ why)
        Right f
          | "calli" `isInfixOf` loweredCalli f
            && not ("Stopwatch" `isInfixOf` loweredCalli f) -> Right 15
          | otherwise -> Left "clock-payload mislowered"
    checkPrimTable :: Either String ()
    checkPrimTable =
      let table = [(FfiInt, "int64"), (FfiWord, "uint64")
                  , (FfiDouble, "float64"), (FfiAddr, "native int")
                  , (FfiVoid, "void")]
          bad = [(prim, want, ffiPrimCil prim)
                | (prim, want) <- table, ffiPrimCil prim /= want]
      in case bad of
        [] -> Right ()
        ((prim, want, got) : _) -> Left ("ffiPrimCil mismatch for "
          ++ show prim ++ ": want " ++ want ++ " got " ++ got)
    checkCalliSig :: Either String ()
    checkCalliSig =
      let want = "calli unmanaged cdecl int64(int64, native int)"
          got = ffiCalliSig [FfiInt, FfiAddr] FfiInt
      in if got == want
        then Right ()
        else Left ("ffiCalliSig mismatch: want " ++ want ++ " got " ++ got)

-- ---------------------------------------------------------------------------
-- Blob leg
-- ---------------------------------------------------------------------------

-- | Single-row resolver pair over one external reference.
blobRef :: CilTypeRef
blobRef = CilTypeRef (Just "mscorlib") "System" "Object"

-- | Resolve the fixture reference to row 1; anything else is unlinked.
blobResolver :: CilTypeRef -> Either String TypeDefOrRef
blobResolver ref
  | ref == blobRef = Right (TDORTypeRef 1)
  | otherwise = Left "b3check: unlinked local type"

-- | Unresolve row 1 back to the fixture reference.
blobUnresolver :: TypeDefOrRef -> Either String CilTypeRef
blobUnresolver tdor = case tdor of
  TDORTypeRef 1 -> Right blobRef
  _ -> Left "b3check: unknown type row"

-- | Signature round-trips plus fail-closed corrupt rejections.
legBlob :: IO Status
legBlob = case blobChecks of
  Left why -> failLeg "mb-clr-tier6-b3-blob" why
  Right n -> pass "mb-clr-tier6-b3-blob" ("checks=" ++ show n)
  where
    blobChecks :: Either String Int
    blobChecks = do
      roundTrip "method-sig"
        (encodeMethodDefSig blobResolver False 0 TInt64 [TInt64, TString])
        (\bytes rest -> case decodeMethodDefSig blobUnresolver bytes of
          Left why -> Left ("decode: " ++ why)
          Right (hasThis, genArity, ret, params, rest1)
            | hasThis -> Left "hasThis set on static sig"
            | genArity /= 0 -> Left "generic arity set on plain sig"
            | ret /= TInt64 -> Left "return mismatch"
            | params /= [TInt64, TString] -> Left "params mismatch"
            | rest1 /= rest -> Left "trailing bytes after sig"
            | otherwise -> Right ())
      roundTrip "generic-inst"
        (encodeTypeSig blobResolver
          (TGenericInst (TClass blobRef) [TInt64, TString]))
        (\bytes rest -> case decodeTypeSig blobUnresolver bytes of
          Left why -> Left ("decode: " ++ why)
          Right (ty, rest1)
            | ty /= TGenericInst (TClass blobRef) [TInt64, TString] ->
                Left "generic instantiation mismatch"
            | rest1 /= rest -> Left "trailing bytes after type"
            | otherwise -> Right ())
      -- Degenerate zero-argument GENERICINST: 0x15, CLASS 0x12,
      -- coded row 1 tag 1 (5), count 0. The encoder refuses this
      -- shape, so the decoder must too.
      case decodeTypeSig blobUnresolver [0x15, 0x12, 0x05, 0x00] of
        Right (ty, _) -> Left ("zero-arg GENERICINST accepted: " ++ show ty)
        Left why
          | "GENERICINST needs at least one argument" `isInfixOf` why ->
              Right ()
          | otherwise -> Left ("zero-arg GENERICINST misrefused: " ++ why)
      case decodeTypeSig blobUnresolver [0x12] of
        Right (ty, _) -> Left ("truncated CLASS sig accepted: " ++ show ty)
        Left _ -> Right ()
      case decodeCompressedUInt [] of
        Right _ -> Left "empty compressed integer accepted"
        Left _ -> Right ()
      case decodeCompressedUInt [0xFF] of
        Right _ -> Left "truncated 5-byte integer accepted"
        Left _ -> Right ()
      case encodeTypeSig blobResolver
             (TGenericInst (TClass blobRef) []) of
        Right _ -> Left "empty generic instantiation encoded"
        Left _ -> Right ()
      -- Compressed-uint 5-byte writer extension round-trips through
      -- the decoder.
      let big = 0x20000000 :: Word32
      case decodeCompressedUInt (encodeCompressedUInt big) of
        Left why -> Left ("5-byte integer: " ++ why)
        Right (got, rest)
          | got == big && null rest -> Right 8
          | otherwise -> Left "5-byte integer mismatch"
    roundTrip :: String -> Either String [Word8]
      -> ([Word8] -> [Word8] -> Either String ()) -> Either String ()
    roundTrip label encoded check = case encoded of
      Left why -> Left (label ++ " encode: " ++ why)
      Right bytes -> check bytes []

-- ---------------------------------------------------------------------------
-- Corrupt-input leg
-- ---------------------------------------------------------------------------

-- | Truncated, empty, and garbage inputs refuse fail-closed.
legCorrupt :: IO Status
legCorrupt = case writeDll b3Assembly of
  Left why -> failLeg "mb-clr-tier6-b3-corrupt" ("write: " ++ why)
  Right dll -> case corruptChecks dll of
    Left why -> failLeg "mb-clr-tier6-b3-corrupt" why
    Right n -> pass "mb-clr-tier6-b3-corrupt" ("checks=" ++ show n)
  where
    corruptChecks :: ByteString -> Either String Int
    corruptChecks dll = do
      refuse "truncated" (BS.take 64 dll)
      refuse "empty" BS.empty
      refuse "garbage" (BS.replicate 4096 0xAB)
      refuse "mz-only" (BS.pack [0x4D, 0x5A])
      Right 4
    refuse :: String -> ByteString -> Either String ()
    refuse label bytes = case verifyDll bytes of
      Right _ -> Left ("corrupt input accepted (" ++ label ++ ")")
      Left _ -> Right ()

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

-- | Entry point: four legs; any @FAIL@ exits nonzero.
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  s1 <- runLeg "mb-clr-tier6-b3-determinism" legDeterminism
  s2 <- runLeg "mb-clr-tier6-b3-ffi" legFfi
  s3 <- runLeg "mb-clr-tier6-b3-blob" legBlob
  s4 <- runLeg "mb-clr-tier6-b3-corrupt" legCorrupt
  case (s1, s2, s3, s4) of
    (Pass, Pass, Pass, Pass) -> exitSuccess
    _ -> exitFailure
