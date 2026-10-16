-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module SubwordAddrCasSelect (selectedEntry) where

import GHC.Exts
import SubwordAddrCasProbes
  ( cas16Addr
  , cas16AliasAddr
  , cas16NeighborAddr
  , cas8Addr
  , cas8AliasAddr
  , cas8NeighborAddr
  )

-- Single-lane entry for the narrow Addr CAS corpus.
--
-- The argument is the packed selector @n = caseIdx *# 2# +# observation@
-- with @caseIdx@ in @0..15@ and @observation@ in @0..1@ (32 selectors).
-- Observation 0 returns the CAS witness, observation 1 the case-specific
-- second observation (lane contents, alias lane, or neighbor lane; see
-- 'SubwordAddrCasProbes' for the frozen per-row contract). Cases 0-3 and 8-11
-- reproduce the 'SubwordAddrCasEntry' rows; cases 4-7 and 12-15 add the exact
-- logical tails, mixed-width alias rows, and neighbor-preservation rows.
-- Out-of-contract inputs alias into the corpus via the 5-bit mask.
--
-- The probes live in 'SubwordAddrCasProbes' so the JSTG consumer must
-- compile both documents together (multi-doc, no one-doc shortcut).
{-# NOINLINE selectedEntry #-}
selectedEntry :: Int# -> Int#
selectedEntry n0 =
  let n = andI# n0 0x1F#
      caseIdx = n `quotInt#` 2#
      observation = n `remInt#` 2#
  in case caseIdx of
    0# -> cas8Addr 0# observation
    1# -> cas8Addr 1# observation
    2# -> cas8Addr 2# observation
    3# -> cas8Addr 3# observation
    4# -> cas8Addr 4# observation
    5# -> cas8Addr 5# observation
    6# -> cas8AliasAddr 0# observation
    7# -> cas8AliasAddr 1# observation
    8# -> cas16Addr 0# observation
    9# -> cas16Addr 1# observation
    10# -> cas16Addr 2# observation
    11# -> cas16Addr 3# observation
    12# -> cas16Addr 4# observation
    13# -> cas16AliasAddr 0# observation
    14# -> cas8NeighborAddr 0# observation
    _# -> cas16NeighborAddr 0# observation
