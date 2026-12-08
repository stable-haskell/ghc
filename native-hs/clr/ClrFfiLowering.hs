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
  , refusedRts
  , clockEntryNames
  , clockEntrySetB3
  , isClockDowncall
  , clockDowncall
  , lowerFfi
  , ppFfi
  , stubKeyB3
  , dedupStubsB3
  , canonicalLoweredB3
  , checkFfiModeB3
  , refusedRtsB8
  , ffiCalliSigB8
  , ppFfiB8
  , sortNubB8
  ) where

import Data.Char (toLower)
import Data.List (isInfixOf, sort)
import qualified Data.Set as Set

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
refusedRts = refusedRtsB8

-- Note [Tier8 B3 FFI Builders]
-- Tier8 tightens the FFI lowering hot paths behind the exact legacy
-- shapes (byte-identical by construction, see Note [B3 Canonical FFI
-- Stubs]): 'refusedRtsB8' lowercases the entry point once instead of
-- twice (the legacy 'refusedRts' mapped 'toLower' separately per
-- needle); 'ffiCalliSigB8'\/'ppFfiB8' render with single-pass
-- 'ShowS' builders instead of @(++)@ chains and 'intercalate' over
-- an intermediate argument list; 'sortNubB8' replaces the quadratic
-- 'nub'-then-'sort' note canonicalization with sort plus adjacent
-- deduplication (identical output: a sorted unique set either way).
-- Every helper is general-purpose and benchmark-agnostic
-- (INV-QUAL-006: no benchmark-name special-casing anywhere in this
-- section).

-- | Single-pass private-RTS refusal: lowercase once, scan twice
-- (see Note [Tier8 B3 FFI Builders]). Identical to the legacy
-- two-map shape by construction.
refusedRtsB8 :: String -> Bool
refusedRtsB8 entry =
  "stgclosure" `isInfixOf` lowered
    || "foreign import prim" `isInfixOf` lowered
  where
    lowered :: String
    lowered = map toLower entry

-- | Monotonic-clock RTS entry points admitted for direct
-- framework lowering (See Note [Foreign Clock Calls] in JstgToCil):
-- the exact zero-payload @(void) -> Word64@ C ABI members of the
-- family, nothing else.
clockEntryNames :: [String]
clockEntryNames =
  ["getMonotonicNSec", "clock_gettime", "ghcjvm_monotonic_ns"]

-- | The admitted clock family as a strict set: @O(log N)@ membership
-- with no per-call list allocation (See Note [B3 CLR Emit Perf] in
-- 'CilDllWriter'). Element-identical to 'clockEntryNames' by
-- construction.
clockEntrySetB3 :: Set.Set String
clockEntrySetB3 = Set.fromList clockEntryNames

-- | Exact-shape clock-downcall admission (See Note [Foreign Clock
-- Calls] in JstgToCil): an unsafe leaf with no address payload and a
-- 64-bit integer result. Mirrors 'JstgToCil.isClockMonotonicCall'
-- (same family, same shape); payload-carrying, safe, or
-- non-integral spellings stay on the P\/Invoke path (or its loud
-- refusals).
isClockDowncall :: FfiSafety -> String -> [FfiPrim] -> FfiPrim -> Bool
isClockDowncall FfiUnsafe entry args ret =
  Set.member entry clockEntrySetB3
    && null args
    && (ret == FfiWord || ret == FfiInt)
-- Every blocking mode is named explicitly: a future 'FfiSafety'
-- variant fails compilation here (via @-Wincomplete-uni-patterns@)
-- instead of silently leaving the P/Invoke path.
isClockDowncall FfiSafe _ _ _ = False
isClockDowncall FfiInterruptible _ _ _ = False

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
ffiCalliSig args ret = ffiCalliSigB8 args ret ""

-- | Single-pass @calli@ descriptor builder: no intermediate argument
-- list, no @(++)@ chain (see Note [Tier8 B3 FFI Builders]). Applying
-- it to the empty output is exactly 'ffiCalliSig'.
ffiCalliSigB8 :: [FfiPrim] -> FfiPrim -> ShowS
ffiCalliSigB8 args ret =
  showString "calli unmanaged cdecl "
    . showString (ffiPrimCil ret)
    . showChar '('
    . renderArgs args
    . showChar ')'
  where
    renderArgs :: [FfiPrim] -> ShowS
    renderArgs [] = id
    renderArgs [a] = showString (ffiPrimCil a)
    renderArgs (a : as) =
      showString (ffiPrimCil a) . showString ", " . renderArgs as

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
-- name, which CoreCLR rejects at load. Every mode first passes
-- 'checkFfiModeB3', so @void@ in argument position refuses here for
-- exports and wrappers exactly as it already did for downcalls; NUL
-- bytes in library and entry names refuse because the @#Strings@
-- heap is NUL-terminated and CoreCLR would resolve a truncated
-- import name.
lowerFfi :: FfiMode -> Either String FfiLowered
lowerFfi mode0 = do
  mode <- checkFfiModeB3 mode0
  case mode of
    FfiDowncall safety lib entry args ret errno
      | refusedRts entry ->
          Left ("refuses private GHC RTS symbol: " ++ entry)
      | null entry ->
          Left "refuses empty FFI entry point"
      | null lib ->
          Left "refuses empty FFI library"
      | '\0' `elem` entry ->
          Left "refuses NUL byte in FFI entry point"
      | '\0' `elem` lib ->
          Left "refuses NUL byte in FFI library"
      | isClockDowncall safety entry args ret ->
          Right (clockDowncall entry)
      | otherwise ->
          Right FfiLowered
            { loweredHasSuppressGc = safety == FfiUnsafe && not errno
            , loweredSupportsLastError = errno || safety /= FfiUnsafe
            , loweredEntryPoint = entry
            , loweredCalli = ffiCalliSig args ret
            , loweredEnterSafe = safety /= FfiUnsafe
            , loweredReversePInvoke = False
            , loweredNotes = notesFor safety errno args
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
    -- INV-FFI-002 pinning lifetimes: unsafe leaves hold the
    -- (owner, byteOffset) GCHandle/fixed anchor for the leaf only;
    -- safe/interruptible downcalls hold the GCHandle across the whole
    -- enterSafeForeignCall/exitSafeForeignCall transition. The anchor
    -- is per-call and released deterministically, so no GC hole exists
    -- on either path. SuppressGCTransition is withheld whenever the
    -- errno channel is observed: Marshal.GetLastPInvokeError needs the
    -- GC transition the suppression would remove.
    notesFor :: FfiSafety -> Bool -> [FfiPrim] -> [String]
    notesFor FfiUnsafe useErrno _ =
      [ "leaf downcall: zero GC state transition overhead"
      , "Addr#/ByteArray# pinned via (owner, byteOffset) GCHandle/fixed anchor (leaf-scoped; released on return, INV-FFI-002)"
      ]
      ++ [ "errno preserved via Marshal.GetLastPInvokeError per fiber" | useErrno ]
      ++ [ "SuppressGCTransition withheld: errno channel needs the GC transition" | useErrno ]
    notesFor safety useErrno _ =
      [ "safe downcall bracketed by enterSafeForeignCall/exitSafeForeignCall"
      , "MaskFrame/bound-thread eligibility checked"
      , "Addr#/ByteArray# pinned via GCHandle held across enterSafeForeignCall/exitSafeForeignCall (released after exitSafeForeignCall, INV-FFI-002)"
      ]
      ++ [ "errno preserved via Marshal.GetLastPInvokeError per fiber" | useErrno ]
      ++ [ "safety=" ++ show safety | useErrno ]

-- | One-line rendering of a lowered descriptor.
ppFfi :: FfiLowered -> String
ppFfi f = ppFfiB8 f ""

-- | Single-pass rendering of a lowered descriptor with no @(++)@
-- chain (see Note [Tier8 B3 FFI Builders]). Applying it to the empty
-- output is exactly 'ppFfi'.
ppFfiB8 :: FfiLowered -> ShowS
ppFfiB8 f =
  showString "entry="
    . showString (loweredEntryPoint f)
    . showString " suppressGc="
    . shows (loweredHasSuppressGc f)
    . showString " lastError="
    . shows (loweredSupportsLastError f)
    . showString " calli="
    . showString (loweredCalli f)

-- ------------------------------------------------------------ B3 stubs
--
-- Note [B3 Canonical FFI Stubs]
-- B3 canonicalizes FFI marshaling stubs so identical downcalls share
-- one descriptor: 'canonicalLoweredB3' sorts and deduplicates the
-- free-text notes deterministically via 'sortNubB8' (sort plus
-- adjacent dedup, so note order never perturbs stub identity);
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

-- | First-occurrence stub deduplication by 'stubKeyB3' (deterministic,
-- strict-set single pass: @O(N log N)@, no quadratic 'elem' scan;
-- See Note [B3 CLR Emit Perf] in 'CilDllWriter'). Output-identical to
-- the legacy list scan (first occurrence wins either way).
dedupStubsB3 :: [FfiLowered] -> [FfiLowered]
dedupStubsB3 = go Set.empty
  where
    go :: Set.Set (String, String, Bool, Bool, Bool)
       -> [FfiLowered] -> [FfiLowered]
    go _ [] = []
    go seen (s : rest)
      | Set.member (stubKeyB3 s) seen = go seen rest
      | otherwise = s : go (Set.insert (stubKeyB3 s) seen) rest

-- | Sorted unique elements of an ordered list: sort once, then drop
-- adjacent duplicates in a single pass (see Note [Tier8 B3 FFI
-- Builders]). The output is exactly @sort (nub xs)@ with no
-- quadratic 'nub'.
sortNubB8 :: Ord a => [a] -> [a]
sortNubB8 = dedupSorted . sort
  where
    dedupSorted :: Eq a => [a] -> [a]
    dedupSorted [] = []
    dedupSorted [x] = [x]
    dedupSorted (x : rest@(y : _))
      | x == y = dedupSorted rest
      | otherwise = x : dedupSorted rest

-- | Canonical lowered descriptor: deterministically ordered,
-- deduplicated notes.
canonicalLoweredB3 :: FfiLowered -> FfiLowered
canonicalLoweredB3 f = f { loweredNotes = sortNubB8 (loweredNotes f) }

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
