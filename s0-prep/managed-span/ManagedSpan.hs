{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- SPDX-License-Identifier: Apache-2.0
--
-- Goal 0031 S0 preparation, queue C (probe fixture), SOURCE ONLY.
--
-- Target-only ManagedSpan unit DRAFT. PROPOSAL ONLY, UNRUN: adopts
-- nothing, freezes nothing, implements nothing. Exact four candidate
-- @ccall unsafe@ STATIC labels from goals/0031 (S0 candidate section,
-- 2026-10-20 concrete revision), carried by the existing JSTG @foreign@
-- encoding. No new JSTG operation, no ghc-internal patch for a new
-- module, no generic-FFI admission, no public Java interop.
--
-- Old POSIX/GMP/MD5 labels are never reused with different meaning.
-- The JVM intrinsic lowering MUST pass the managed @ByteArray@ object
-- through the unlifted lane, so this same Haskell signature does NOT
-- imply ordinary native FFI compatibility; the native C payload oracle
-- (s0_oracle.h/.c) cannot establish the JVM object path. Actual
-- O0/O1/O2 export shape is UNPROVED (first milestone).
module GHC.JVM.Internal.ManagedSpan
  ( cRealm
  , cCapture
  , cWriteback
  , cRelease
  , S0Failure (..)
  , decodeWriteback
  , decodeRelease
  , OracleCaptureArgs (..)
  , OracleWritebackArgs (..)
  , s0MaxSnapshot
  , mkOracleCaptureArgs
  , mkOracleWritebackArgs
  ) where

import GHC.Exts (ByteArray#, Int#, MutableByteArray#, RealWorld, Word#)
import GHC.Word (Word (..))

-- | @foreign import ccall unsafe "ghcjvm_s0_realm_v1" cRealm :: IO Word@
-- Lane: void -> word. Returns 0 on any refusal. Realm serials are
-- JVM-lifetime unique positive 63-bit serials (1..Long.MAX_VALUE).
foreign import ccall unsafe "ghcjvm_s0_realm_v1" cRealm
  :: IO Word

-- | @foreign import ccall unsafe "ghcjvm_s0_capture_v1" cCapture@
-- Lane: unlifted,int,int,void -> word. Takes the source 'ByteArray#',
-- offset and length; captures at most 4096 bytes into an isolated
-- snapshot. Returns 0 (documented generic refusal) on bad source or
-- bounded exhaustion (one outstanding snapshot per realm).
foreign import ccall unsafe "ghcjvm_s0_capture_v1" cCapture
  :: ByteArray# -> Int# -> Int# -> IO Word

-- | @foreign import ccall unsafe "ghcjvm_s0_writeback_v1" cWriteback@
-- Lane: word,word,unlifted,int,int,void -> int. First two 'Word#'
-- arguments are the (realm, incarnation) token; then destination
-- 'MutableByteArray#', offset, length. Returns 'Int' status code.
foreign import ccall unsafe "ghcjvm_s0_writeback_v1" cWriteback
  :: Word# -> Word# -> MutableByteArray# RealWorld
  -> Int# -> Int# -> IO Int

-- | @foreign import ccall unsafe "ghcjvm_s0_release_v1" cRelease@
-- Lane: word,word,void -> int. Takes the (realm, incarnation) token.
-- Returns 0 when invalidated; BUSY while a borrow is active.
foreign import ccall unsafe "ghcjvm_s0_release_v1" cRelease
  :: Word# -> Word# -> IO Int

-- | Total Haskell status decoder. Unknown future codes map to the
-- catch-all failure (fail closed). Runtime expected failures return
-- defined codes, never uncaught Java exceptions across the FFI ABI.
data S0Failure
  = S0LengthMismatch       -- ^ writeback -1
  | S0OffsetBoundsNarrow   -- ^ writeback -2: offset/bounds/narrowing
  | S0FrozenOrMutability   -- ^ writeback -3: frozen dest / mutability
  | S0DestinationLifted    -- ^ writeback -4: lifted cells in DESTINATION span
  | S0StaleRevoked         -- ^ writeback -5 / release -1: stale/revoked token
  | S0RealmMismatchClosed  -- ^ writeback -6 / release -2: realm mismatch/closed
  | S0Busy                 -- ^ writeback -7 / release -7: concurrent use / closing
  | S0UnknownCode Int      -- ^ catch-all: fail closed on future codes
  deriving (Eq, Show)

-- | Total decoder for writeback codes: 0 success; -1 length mismatch;
-- -2 offset/bounds/narrowing; -3 frozen destination or mutability
-- violation; -4 registered lifted cells in the DESTINATION span;
-- -5 stale/revoked token; -6 realm mismatch or closed realm; -7 BUSY.
decodeWriteback :: Int -> Either S0Failure ()
decodeWriteback 0    = Right ()
decodeWriteback (-1) = Left S0LengthMismatch
decodeWriteback (-2) = Left S0OffsetBoundsNarrow
decodeWriteback (-3) = Left S0FrozenOrMutability
decodeWriteback (-4) = Left S0DestinationLifted
decodeWriteback (-5) = Left S0StaleRevoked
decodeWriteback (-6) = Left S0RealmMismatchClosed
decodeWriteback (-7) = Left S0Busy
decodeWriteback code = Left (S0UnknownCode code)

-- | Total decoder for release codes: 0 invalidated (success); -1
-- stale/repeated/unknown token; -2 realm mismatch or closed realm;
-- -7 BUSY while a borrow is active.
decodeRelease :: Int -> Either S0Failure ()
decodeRelease 0    = Right ()
decodeRelease (-1) = Left S0StaleRevoked
decodeRelease (-2) = Left S0RealmMismatchClosed
decodeRelease (-7) = Left S0Busy
decodeRelease code = Left (S0UnknownCode code)

-- ------------------------------------------------------------------
-- Native-oracle ADAPTER (source-level acceptance spec ONLY; UNRUN).
--
-- ABI TRUTH: the four JVM labels above and the four native oracle
-- labels in s0_oracle.h/.c are DIFFERENT interfaces. They share only
-- the scalar status/token domains (realm/incarnation serials, 'Int'
-- status codes); labels, arities, and first-argument kinds differ:
--
--   JVM cRealm     "ghcjvm_s0_realm_v1"     0 value args (void -> word)
--   Oracle         s0_realm_v1              0 args (void -> uint64_t)
--   JVM cCapture   "ghcjvm_s0_capture_v1"   3 value args:
--                    ByteArray# object, off, len
--   Oracle         s0_capture_v1            4 args:
--                    payload pointer, srclen, off, len
--   JVM cWriteback "ghcjvm_s0_writeback_v1" 5 value args:
--                    realm, incarnation, MutableByteArray# object, off, len
--   Oracle         s0_writeback_v1          6 args:
--                    realm, tok, payload pointer, dstlen, off, len
--   JVM cRelease   "ghcjvm_s0_release_v1"   2 value args: realm, incarnation
--   Oracle         s0_release_v1            2 args: realm, tok
--
-- Managed-OBJECT vs native-payload-ptr: on the JVM path the intrinsic
-- lowering passes the managed ByteArray object through the unlifted
-- lane (bounds come from the object itself); on the oracle path the
-- caller passes an ordinary payload pointer PLUS the actual array
-- length (srclen/dstlen) and the oracle copies INSIDE the call, never
-- retaining the pointer. One MUST NOT be invoked through the other.
--
-- This adapter maps scalars only and pins the length plumbing: the
-- milestone harness takes the ACTUAL array lengths (the bound a
-- 'sizeofByteArray#'-style query would report, never a guess) into
-- 'ocSrcLen'/'owDstLen'. Negatives are refused in Haskell, so the C
-- oracle never sees them (its defensive negative path is unreachable
-- from validated callers); length-vs-live-entry (-1), stale/revoked
-- (-5), realm-mismatch (-6), and BUSY (-7) are decided oracle-side.
-- This adapter NEVER describes a C call with a NULL/invalid pointer
-- or a negative/out-of-bounds length.
--
-- Scope fences (unchanged): no foreign imports for the s0_* labels
-- here (no generic-FFI admission, no Primops.spec entries, no profile
-- rows for s0_*), no Addr# carrier, no dlopen-style native library
-- escape. The oracle cannot establish the JVM object path.
-- ------------------------------------------------------------------

-- | Maximum snapshot bytes one oracle capture copies. Mirrors
-- S0_MAX_SNAPSHOT in s0_oracle.h as a value, not a proof.
s0MaxSnapshot :: Int
s0MaxSnapshot = 4096

-- | Validated oracle-side capture arguments: the actual source length
-- bound plus the span. The payload pointer itself is NOT modeled
-- here: at the milestone the harness supplies the valid pinned
-- payload pointer for the same array whose actual length is
-- 'ocSrcLen'.
data OracleCaptureArgs = OracleCaptureArgs
  { ocSrcLen :: Int
  , ocOff :: Int
  , ocLen :: Int
  } deriving (Eq, Show)

-- | Validated oracle-side writeback arguments: realm/incarnation
-- token, the actual destination length bound, plus the span. Same
-- pointer discipline as 'OracleCaptureArgs'.
data OracleWritebackArgs = OracleWritebackArgs
  { owRealm :: Word
  , owTok :: Word
  , owDstLen :: Int
  , owOff :: Int
  , owLen :: Int
  } deriving (Eq, Show)

-- | Build validated oracle capture arguments. 'Nothing' is the
-- documented generic refusal (capture 0): bad source, any negative,
-- over-capacity length, or an out-of-bounds span (overflow-safe
-- ordering: 'off <= srcLen' is checked before 'len <= srcLen - off').
-- The one-outstanding-snapshot exhaustion policy is decided
-- oracle-side.
mkOracleCaptureArgs :: Int -> Int -> Int -> Maybe OracleCaptureArgs
mkOracleCaptureArgs srcLen off len
  | srcLen < 0 || off < 0 || len < 0 = Nothing
  | len > s0MaxSnapshot = Nothing
  | off > srcLen = Nothing
  | len > srcLen - off = Nothing
  | otherwise = Just (OracleCaptureArgs srcLen off len)

-- | Build validated oracle writeback arguments. Negative inputs and
-- spans outside the ACTUAL destination length are refused in Haskell
-- ('S0OffsetBoundsNarrow'), so C never sees them; the length-vs-live-
-- entry check (-1) and token/realm checks (-5/-6/-7) stay oracle-side.
mkOracleWritebackArgs :: Word -> Word -> Int -> Int -> Int
                      -> Either S0Failure OracleWritebackArgs
mkOracleWritebackArgs realm tok dstLen off len
  | dstLen < 0 || off < 0 || len < 0 = Left S0OffsetBoundsNarrow
  | off > dstLen = Left S0OffsetBoundsNarrow
  | len > dstLen - off = Left S0OffsetBoundsNarrow
  | otherwise = Right (OracleWritebackArgs realm tok dstLen off len)
