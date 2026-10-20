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
