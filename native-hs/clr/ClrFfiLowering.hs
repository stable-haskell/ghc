-- SPDX-License-Identifier: Apache-2.0
-- | ECMA-335 CIL lowering for the three Haskell C FFI modes.
--
-- Pure metadata descriptors only: leaf downcalls carry @ImplMap@
-- (@PInvokeMap@ @cdecl@ @NoMangle@) plus a @SuppressGCTransition@
-- custom-attribute blob and a @calli unmanaged cdecl@ descriptor;
-- safe\/interruptible and errno-observing downcalls omit the
-- suppression, set @PInvokeMap SupportsLastError (0x0040)@ and are
-- bracketed by RTS @enterSafeForeignCall@\/@exitSafeForeignCall@;
-- exports and wrappers become @[UnmanagedCallersOnly]@ reverse-PInvoke
-- stubs that acquire a 'Capability' and root @GCHandle@s. Raw Haskell
-- 'Closure' references never escape into unmanaged C
-- (@INV-HEAP-005@), and private GHC RTS symbols (@StgClosure*@,
-- handwritten Cmm @foreign import prim@) are refused loudly
-- (@INV-FFI-003@).
module ClrFfiLowering
  ( FfiSafety (..)
  , FfiPrim (..)
  , FfiMode (..)
  , FfiLowered (..)
  , pinvokeSupportsLastError
  , suppressGcTransitionType
  , unmanagedCallersOnlyType
  , ffiPrimCil
  , ffiCalliSig
  , isLeafDowncall
  , clockEntryNames
  , isClockDowncall
  , clockDowncall
  , lowerFfi
  , ppFfi
  , stubKeyB3
  , dedupStubsB3
  , canonicalLoweredB3
  , checkFfiModeB3
  ) where

import Data.Char (toLower)
import Data.List (intercalate, isInfixOf, sort)

-- | Downcall blocking behaviour.
data FfiSafety
  = FfiUnsafe
  | FfiSafe
  | FfiInterruptible
  deriving (Show, Eq)

-- | Marshallable primitive payloads.
data FfiPrim
  = FfiInt
  | FfiWord
  | FfiDouble
  | FfiAddr
  | FfiVoid
  deriving (Show, Eq)

-- | The three Haskell C FFI modes (plus 'errno' observation).
data FfiMode
  = FfiDowncall
      { ffiSafety :: !FfiSafety
      , ffiLib :: !String
      , ffiEntry :: !String
      , ffiArgs :: ![FfiPrim]
      , ffiRet :: !FfiPrim
      , ffiErrno :: !Bool
      }
  | FfiExport
      { ffiEntry :: !String
      , ffiArgs :: ![FfiPrim]
      , ffiRet :: !FfiPrim
      }
  | FfiWrapper
      { ffiEntry :: !String
      , ffiArgs :: ![FfiPrim]
      , ffiRet :: !FfiPrim
      }
  deriving (Show, Eq)

-- | Lowered CIL metadata descriptor for one FFI mode.
data FfiLowered = FfiLowered
  { loweredHasSuppressGc :: !Bool
  , loweredSupportsLastError :: !Bool
  , loweredEntryPoint :: !String
  , loweredCalli :: !String
  , loweredEnterSafe :: !Bool
  , loweredReversePInvoke :: !Bool
  , loweredNotes :: ![String]
  } deriving (Show, Eq)

-- | @PInvokeMap@ @SupportsLastError@ bit (@0x0040@).
pinvokeSupportsLastError :: Int
pinvokeSupportsLastError = 0x0040

-- | Attribute type name for leaf-downcall GC-transition suppression.
suppressGcTransitionType :: String
suppressGcTransitionType =
  "System.Runtime.InteropServices.SuppressGCTransitionAttribute"

-- | Attribute type name for reverse-PInvoke entry stubs.
unmanagedCallersOnlyType :: String
unmanagedCallersOnlyType =
  "System.Runtime.InteropServices.UnmanagedCallersOnlyAttribute"

-- | Refuse private GHC RTS symbols loudly (INV-FFI-003).
refusedRts :: String -> Bool
refusedRts entry =
  "stgclosure" `isInfixOf` map toLower entry
  || "foreign import prim" `isInfixOf` map toLower entry

-- | Monotonic-clock RTS entry points admitted for direct
-- framework lowering (See Note [Foreign Clock Calls] in JstgToCil):
-- the exact zero-payload @(void) -> Word64@ C ABI members of the
-- family, nothing else.
clockEntryNames :: [String]
clockEntryNames =
  ["getMonotonicNSec", "clock_gettime", "ghcjvm_monotonic_ns"]

-- | Exact-shape clock-downcall admission (See Note [Foreign Clock
-- Calls] in JstgToCil): an unsafe leaf with no address payload and a
-- 64-bit integer result. Mirrors 'JstgToCil.isClockMonotonicCall'
-- (same family, same shape); payload-carrying, safe, or
-- non-integral spellings stay on the P\/Invoke path (or its loud
-- refusals).
isClockDowncall :: FfiSafety -> String -> [FfiPrim] -> FfiPrim -> Bool
isClockDowncall FfiUnsafe entry args ret =
  entry `elem` clockEntryNames
    && null args
    && (ret == FfiWord || ret == FfiInt)
isClockDowncall _ _ _ _ = False

-- | Framework-call descriptor for an admitted monotonic-clock
-- downcall (See Note [Foreign Clock Calls] in JstgToCil): direct
-- @System.Diagnostics.Stopwatch@ readout with no unmanaged
-- transition, so no @PInvokeMap@, no @SuppressGCTransition@, no
-- safe-bracketing, and no errno channel.
clockDowncall :: String -> FfiLowered
clockDowncall entry = FfiLowered
  { loweredHasSuppressGc = False
  , loweredSupportsLastError = False
  , loweredEntryPoint = entry
  , loweredCalli =
      "framework call [System.Runtime]System.Diagnostics.Stopwatch"
        ++ "::GetTimestamp scaled by get_Frequency (no unmanaged transition)"
  , loweredEnterSafe = False
  , loweredReversePInvoke = False
  , loweredNotes =
      [ "monotonic nanoseconds via Stopwatch.GetTimestamp/get_Frequency"
      , "no PInvokeMap, no SuppressGCTransition: no unmanaged transition occurs"
      , "errno channel not applicable to the framework clock"
      ]
  }

-- | Total marshalling map from an 'FfiPrim' payload to its CIL
-- stack-slot spelling. The single shared definition behind every
-- @calli@ descriptor (see 'ffiCalliSig'): @int64@/@uint64@ carry
-- 'FfiInt'/'FfiWord', @native int@ carries pinned 'FfiAddr' anchors,
-- and @void@ only ever appears in return position.
ffiPrimCil :: FfiPrim -> String
ffiPrimCil FfiInt = "int64"
ffiPrimCil FfiWord = "uint64"
ffiPrimCil FfiDouble = "float64"
ffiPrimCil FfiAddr = "native int"
ffiPrimCil FfiVoid = "void"

-- | Total @calli unmanaged cdecl@ descriptor for an argument list and
-- result. Every leaf downcall shares this one rendering, so two
-- modes with the same payload always name the same signature.
ffiCalliSig :: [FfiPrim] -> FfiPrim -> String
ffiCalliSig args ret =
  "calli unmanaged cdecl " ++ ffiPrimCil ret
    ++ "(" ++ intercalate ", " (map ffiPrimCil args) ++ ")"

-- | True when a lowered descriptor needs no RTS bracketing, no
-- last-error channel, and no reverse-P/Invoke roots: the emitter may
-- lower it as a bare leaf (a @calli@ with no frame, or a @tail.@
-- call to one) instead of bracketing it with
-- @enterSafeForeignCall@\/@exitSafeForeignCall@. Unsafe blittable
-- leaves and admitted framework-clock reads are leaves; safe,
-- interruptible, errno-observing, export, and wrapper modes are not.
isLeafDowncall :: FfiLowered -> Bool
isLeafDowncall f =
  not (loweredEnterSafe f)
    && not (loweredSupportsLastError f)
    && not (loweredReversePInvoke f)

-- | Lower one FFI mode to its CIL metadata descriptor. Empty entry
-- points and (for downcalls) empty libraries refuse fail-closed:
-- the writer would have to emit an empty @ImplMap@\/@ModuleRef@
-- name, which CoreCLR rejects at load.
lowerFfi :: FfiMode -> Either String FfiLowered
lowerFfi mode = case mode of
  FfiDowncall safety lib entry args ret errno
    | refusedRts entry ->
        Left ("refuses private GHC RTS symbol: " ++ entry)
    | null entry ->
        Left "refuses empty FFI entry point"
    | null lib ->
        Left "refuses empty FFI library"
    | isClockDowncall safety entry args ret ->
        Right (clockDowncall entry)
    | otherwise ->
        Right FfiLowered
          { loweredHasSuppressGc = safety == FfiUnsafe
          , loweredSupportsLastError = errno || safety /= FfiUnsafe
          , loweredEntryPoint = entry
          , loweredCalli = ffiCalliSig args ret
          , loweredEnterSafe = safety /= FfiUnsafe
          , loweredReversePInvoke = False
          , loweredNotes = notesFor safety errno
          }
  FfiExport entry _args _ret
    | refusedRts entry ->
        Left ("refuses private GHC RTS symbol: " ++ entry)
    | null entry ->
        Left "refuses empty FFI entry point"
    | otherwise ->
        Right FfiLowered
          { loweredHasSuppressGc = False
          , loweredSupportsLastError = False
          , loweredEntryPoint = entry
          , loweredCalli = "unmanaged [Cdecl] reverse-PInvoke stub"
          , loweredEnterSafe = False
          , loweredReversePInvoke = True
          , loweredNotes =
              [ "acquires Capability"
              , "registers GCHandle roots; raw Closure refs never escape"
              , "releases temporary roots on return"
              ]
          }
  FfiWrapper entry _args _ret
    | refusedRts entry ->
        Left ("refuses private GHC RTS symbol: " ++ entry)
    | null entry ->
        Left "refuses empty FFI entry point"
    | otherwise ->
        Right FfiLowered
          { loweredHasSuppressGc = False
          , loweredSupportsLastError = False
          , loweredEntryPoint = entry
          , loweredCalli = "delegate* unmanaged[Cdecl] FunPtr stub"
          , loweredEnterSafe = False
          , loweredReversePInvoke = True
          , loweredNotes =
              [ "FunPtr callback via UnmanagedCallersOnly stub"
              , "registers GCHandle roots; raw Closure refs never escape"
              ]
          }
  where
    notesFor :: FfiSafety -> Bool -> [String]
    notesFor FfiUnsafe useErrno =
      [ "leaf downcall: zero GC state transition overhead"
      , "Addr# pinned via (owner, byteOffset) GCHandle/fixed anchor"
      ]
      ++ [ "errno preserved via Marshal.GetLastPInvokeError per fiber" | useErrno ]
    notesFor safety useErrno =
      [ "safe downcall bracketed by enterSafeForeignCall/exitSafeForeignCall"
      , "MaskFrame/bound-thread eligibility checked"
      ]
      ++ [ "errno preserved via Marshal.GetLastPInvokeError per fiber" | useErrno ]
      ++ [ "safety=" ++ show safety | useErrno ]

-- | One-line rendering of a lowered descriptor.
ppFfi :: FfiLowered -> String
ppFfi f =
  "entry=" ++ loweredEntryPoint f
  ++ " suppressGc=" ++ show (loweredHasSuppressGc f)
  ++ " lastError=" ++ show (loweredSupportsLastError f)
  ++ " calli=" ++ loweredCalli f

-- ------------------------------------------------------------ B3 stubs
--
-- Note [B3 Canonical FFI Stubs]
-- B3 canonicalizes FFI marshaling stubs so identical downcalls share
-- one descriptor: 'canonicalLoweredB3' sorts and deduplicates the
-- free-text notes deterministically (first-occurrence dedup, then a
-- total sort, so note order never perturbs stub identity);
-- 'stubKeyB3' names the identity that matters for emission (entry
-- point, @calli@ descriptor, and the three boolean channels);
-- 'dedupStubsB3' drops descriptors with identical keys
-- (first wins, deterministic). 'checkFfiModeB3' is the fail-closed
-- front of the same canonicalization: @void@ only occurs in return
-- position (a @void@ argument would emit an unrepresentable @calli@
-- parameter), so argument-carrying @FfiVoid@ payloads are refused.

-- | Stub identity for emission: entry point, @calli@ descriptor,
-- and the three boolean channels.
stubKeyB3 :: FfiLowered -> (String, String, Bool, Bool, Bool)
stubKeyB3 f =
  ( loweredEntryPoint f
  , loweredCalli f
  , loweredHasSuppressGc f
  , loweredSupportsLastError f
  , loweredReversePInvoke f
  )

-- | First-occurrence stub deduplication by 'stubKeyB3' (deterministic).
dedupStubsB3 :: [FfiLowered] -> [FfiLowered]
dedupStubsB3 = go []
  where
    go :: [(String, String, Bool, Bool, Bool)] -> [FfiLowered] -> [FfiLowered]
    go _ [] = []
    go seen (s : rest)
      | stubKeyB3 s `elem` seen = go seen rest
      | otherwise = s : go (stubKeyB3 s : seen) rest

-- | Canonical lowered descriptor: deterministically ordered,
-- deduplicated notes.
canonicalLoweredB3 :: FfiLowered -> FfiLowered
canonicalLoweredB3 f = f { loweredNotes = sort (dedupNotes (loweredNotes f)) }
  where
    dedupNotes :: [String] -> [String]
    dedupNotes [] = []
    dedupNotes (n : ns)
      | n `elem` ns = dedupNotes ns
      | otherwise = n : dedupNotes ns

-- | Fail-closed FFI mode canonicalization: @void@ only occurs in
-- return position.
checkFfiModeB3 :: FfiMode -> Either String FfiMode
checkFfiModeB3 mode = case mode of
  FfiDowncall safety lib entry args ret errno ->
    if null (filter isVoidArg args)
      then Right (FfiDowncall safety lib entry args ret errno)
      else Left "refuses void FFI argument (void only in return position)"
  FfiExport entry args ret ->
    if null (filter isVoidArg args)
      then Right (FfiExport entry args ret)
      else Left "refuses void FFI argument (void only in return position)"
  FfiWrapper entry args ret ->
    if null (filter isVoidArg args)
      then Right (FfiWrapper entry args ret)
      else Left "refuses void FFI argument (void only in return position)"
  where
    isVoidArg :: FfiPrim -> Bool
    isVoidArg prim = case prim of
      FfiInt -> False
      FfiWord -> False
      FfiDouble -> False
      FfiAddr -> False
      FfiVoid -> True
