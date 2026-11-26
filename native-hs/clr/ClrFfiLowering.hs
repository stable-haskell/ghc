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
  , clockEntryNames
  , isClockDowncall
  , clockDowncall
  , lowerFfi
  , ppFfi
  ) where

import Data.Char (toLower)
import Data.List (intercalate, isInfixOf)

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

-- | Lower one FFI mode to its CIL metadata descriptor.
lowerFfi :: FfiMode -> Either String FfiLowered
lowerFfi mode = case mode of
  FfiDowncall safety _lib entry args ret errno
    | refusedRts entry ->
        Left ("refuses private GHC RTS symbol: " ++ entry)
    | isClockDowncall safety entry args ret ->
        Right (clockDowncall entry)
    | otherwise ->
        Right FfiLowered
          { loweredHasSuppressGc = safety == FfiUnsafe
          , loweredSupportsLastError = errno || safety /= FfiUnsafe
          , loweredEntryPoint = entry
          , loweredCalli = calliFor args ret
          , loweredEnterSafe = safety /= FfiUnsafe
          , loweredReversePInvoke = False
          , loweredNotes = notesFor safety errno
          }
  FfiExport entry _args _ret
    | refusedRts entry ->
        Left ("refuses private GHC RTS symbol: " ++ entry)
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
    cilPrim :: FfiPrim -> String
    cilPrim FfiInt = "int64"
    cilPrim FfiWord = "uint64"
    cilPrim FfiDouble = "float64"
    cilPrim FfiAddr = "native int"
    cilPrim FfiVoid = "void"

    calliFor :: [FfiPrim] -> FfiPrim -> String
    calliFor args ret =
      "calli unmanaged cdecl " ++ cilPrim ret
        ++ "(" ++ intercalate ", " (map cilPrim args) ++ ")"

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
