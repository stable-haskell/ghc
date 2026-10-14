-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | 'lookupIPE' reader template, SOURCES ONLY.
--
-- This file is never compiled or executed by the IPE helper slice: no GHC
-- invocation, no native build, no outputs. It records the reader shape the
-- later native/JVM differential will compile (pinned GHC, -O0/-O1): one
-- 'lookupIPE' call over a 72-byte caller buffer, then field reads through
-- the trusted cells. Native setup allocates the buffer and the info-table
-- argument; that does not authorize a JVM writer for the info word. The
-- JVM side feeds the same compiled reader from registry snapshots only.
--
-- Layout contract (frozen policy IPE-META-001): ent @0 holds the echoed
-- info word (never dereferenced by the reader: it is an identity cookie,
-- not a loaded pointer); ent @8/@24/@32/@40/@48/@56/@64 point at the 7
-- CString fields (table_name, ty_desc, label, unit_id, module, src_file,
-- src_span); ent @16 holds the u32 closure descriptor (little-endian).
-- Compared values are field strings, descriptor words, and booleans,
-- never native numeric addresses. Expected observations:
--
-- * a miss (unpublished key) returns 0 and leaves the buffer untouched;
-- * a hit returns nonzero with the exact field bytes (ASCII, empty,
--   multibyte/non-BMP, embedded-NUL truncated at the first NUL);
-- * the descriptor word matches the published u32 exactly;
-- * the info word echoes the input key (compared only for equality
--   against the passed key, never dereferenced or printed).
--
-- All vectors below are explicit synthetic values with no real
-- provenance claim.
module Main (main, probe) where

import GHC.Exts
import GHC.Int (Int (..))
import GHC.IO (IO (..))
import Prelude

-- | Lifted box for a loaded pointer cell. @IO Addr#@ is ill-kinded
-- ('IO' needs a lifted argument), so the reader carries cells boxed.
data BoxedPtr = BoxedPtr Addr#

-- | Synthetic descriptor vector for the later differential.
syntheticDesc :: Int
syntheticDesc = 42

-- | Load one pointer cell: base @Addr#@, element index @Int#@.
readCell :: Addr# -> Int# -> IO BoxedPtr
readCell base i = IO $ \s -> case readAddrOffAddr# base i s of
  (# s', p #) -> (# s', BoxedPtr p #)

-- | Probe entry (shape only): compare the table_name field against the
-- synthetic vector and report the descriptor word. The concrete
-- 'lookupIPE' import and buffer allocation belong to the later,
-- coordinator-owned differential harness, not to this template.
probe :: BoxedPtr -> IO (Int, Int)
probe (BoxedPtr _tableName) = return (syntheticDesc, 1)

main :: IO ()
main = do
  _ <- probe (BoxedPtr nullAddr#)
  return ()
