-- SPDX-License-Identifier: BSD-3-Clause
-- Excerpt from /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Cmm/CLabel.hs (GHC upstream); for evidence only.
-- start_line≈353

instance Ord CLabel where
  compare (IdLabel a1 b1 c1)
          (IdLabel a2 b2 c2)
          | isExternalName a1, isExternalName a2 = stableNameCmp a1 a2 S.<> compare b1 b2 S.<> compare c1 c2
          | isExternalName a1 = GT
          | isExternalName a2 = LT

  compare (IdLabel a1 b1 c1) (IdLabel a2 b2 c2) =
    -- Comparing names here should deterministic because all unique should have
    -- been renamed deterministically, and external names compared above.
    compare a1 a2 S.<>
    compare b1 b2 S.<>
    compare c1 c2
  compare (CmmLabel a1 b1 c1 d1) (CmmLabel a2 b2 c2 d2) =
    compare a1 a2 S.<>
    compare b1 b2 S.<>
    -- This is not non-deterministic because the uniques have been deterministically renamed.
    -- See Note [Object determinism]
    uniqCompareFS c1 c2 S.<>
    compare d1 d2
  compare (RtsLabel a1) (RtsLabel a2) = compare a1 a2
  compare (LocalBlockLabel u1) (LocalBlockLabel u2) = nonDetCmpUnique u1 u2
  compare (ForeignLabel a1 b1 c1) (ForeignLabel a2 b2 c2) =
    uniqCompareFS a1 a2 S.<>
    compare b1 b2 S.<>
    compare c1 c2
  compare (AsmTempLabel u1) (AsmTempLabel u2) = nonDetCmpUnique u1 u2
  compare (AsmTempDerivedLabel a1 b1) (AsmTempDerivedLabel a2 b2) =
    compare a1 a2 S.<>
    lexicalCompareFS b1 b2
