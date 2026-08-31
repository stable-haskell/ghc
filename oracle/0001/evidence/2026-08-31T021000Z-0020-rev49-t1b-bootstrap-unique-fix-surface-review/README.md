<!-- SPDX-License-Identifier: Apache-2.0 -->
# 021000Z — Bootstrap Unique fix-surface review

Independent read-only adversarial review of
`2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface`
(against prior locus review `004000Z`).

**Verdict:** ACCEPT-WITH-ERRATA.
**implementation_permitted:** true (bounded C3 only).
**minimal_permitted_fix:** `nix/optp_out_stable.py::ghc_argv_after_transform coerce -j1 when inject_object_determinism=False`
**heavy_build_permitted / ac6 / push:** false.

## Answers

1. Unique-flag wrapper **cannot** close both residual classes — proven on Hub (A+B under fixed Unique + `-j8`; `-fobject-determinism` impossible on 9.8.4).
2. **C3** is an acceptably named single minimal wrapper surface.
3. Hub→stage1 Message/NoRegs transfer remains **inference**, but Hub + Cabal `ghc-options: -j` analogy is strong enough for a **unit-tested coerce-j1** slice without claiming AC6.

No production nix/compiler edit and no builds in this review slice.
