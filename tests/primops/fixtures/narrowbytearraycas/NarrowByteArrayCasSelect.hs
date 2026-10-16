-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module NarrowByteArrayCasSelect (selectedEntry) where

import GHC.Exts
import NarrowByteArrayCasProbes (cas16Heap, cas16Pinned, cas8Heap, cas8Pinned)

-- Single-lane entry for the narrow ByteArray CAS corpus.
--
-- The argument is the packed selector @n = caseIdx *# 2# +# observation@
-- with @caseIdx@ in @0..15@ and @observation@ in @0..1@. Cases 0-3 run
-- 'cas8Heap' on lanes 0-3, 4-7 run 'cas8Pinned' on lanes 4-7, 8-11 run
-- 'cas16Heap' on lanes 0-3, and 12-15 run 'cas16Pinned' on lanes 0-3.
-- Observation 0 returns the CAS witness, observation 1 the lane contents.
-- Out-of-contract inputs deterministically return the sentinel.
--
-- The probes live in 'NarrowByteArrayCasProbes' so the JSTG consumer must
-- compile both documents together (multi-doc, no one-doc shortcut).
{-# NOINLINE selectedEntry #-}
selectedEntry :: Int# -> Int#
selectedEntry n0 =
  let n = andI# n0 0x1F#
      caseIdx = n `quotInt#` 2#
      observation = n `remInt#` 2#
  in case caseIdx of
    0# -> cas8Heap 0# observation
    1# -> cas8Heap 1# observation
    2# -> cas8Heap 2# observation
    3# -> cas8Heap 3# observation
    4# -> cas8Pinned 0# observation
    5# -> cas8Pinned 1# observation
    6# -> cas8Pinned 2# observation
    7# -> cas8Pinned 3# observation
    8# -> cas16Heap 0# observation
    9# -> cas16Heap 1# observation
    10# -> cas16Heap 2# observation
    11# -> cas16Heap 3# observation
    12# -> cas16Pinned 0# observation
    13# -> cas16Pinned 1# observation
    14# -> cas16Pinned 2# observation
    _# -> cas16Pinned 3# observation
