<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 017000Z FS1 TDD blocker closure → implementation permission

**Subject:** `2026-09-01T017000Z-0020-rev49-c3-fs1-source-argv-tdd-blocker-closure`  
**Tests:** `tests/provenance/test_optp_fs1_source_argv_tdd_017000Z.py`  
**Prior reject:** `2026-09-01T016000Z-0020-rev49-c3-fs1-source-argv-tdd-implement-review`  
**This package:** `2026-09-01T018000Z-0020-rev49-c3-fs1-source-argv-tdd-implement-review`  
**Author:** Moritz Angermann <moritz@zw3rk.com>

## Verdict

**ACCEPT-WITH-ERRATA** — all six 016 implement-gate blockers are closed.
**`implementation_permitted=true`** for the named option-(a) FS1 edit only.
**`fix_permitted=false`**. Rule-14 / build / retry / AC6 / push remain
**false**. expectedFailure is **no longer** the sole regression proof.

## 016 blocker disposition

| Blocker | Disposition |
| --- | --- |
| Cabal find-module characterization + invariants | **CLOSED** (GHC pos/neg/boundary/option-a + preserve tests) |
| Dual-absolutize after transform + second site / `ghc_argv_after_transform` for absolute-`$out` `.hs` | **CLOSED** (parent `46397aa` green failing-first at all sites) |
| Boundaries: non-`$out` abs, bare filename, FS2, package-db | **CLOSED** |
| Option (a) vs (b) chosen | **CLOSED** → **(a)** |
| Makefile column-0 wiring executes suite | **CLOSED** (`make -n native-ghc-recipe` emits 017) |
| Failing-first on parent not only expectedFailure | **CLOSED** |

## Minimal permitted edit (do not apply in this review)

- **File:** `nix/optp_out_stable.py`
- **Option:** **(a)** relative basename + `exec_cwd` = module directory
- **Not authorized:** option (b) stable abs prefix
- **Functions:** `transform`, `ghc_argv_after_transform` (helpers may be touched)
- **Dual-absolutize survival:** required after ≈3598–3599 and ≈3891–3892; prefer basename (early-return safe) over relative-with-separators
- **Must preserve:** bare early-return; non-`$out` abs `.hs`; `-package-db`; FS2 `-I` SHADOW; no bare basename with `cwd`=package root without `-ilib`

## Errata (non-blocking)

1. Empty 017 `cabal-find-module-option-a.log` / `…-relative-path.log` (empty SHA); live unittest arms still green.
2. Implement slice must flip pre-FS1 gap greens + aspirational expectedFailure into dual-survival greens without weakening preserve invariants.
3. Makefile 017 wiring is working-tree vs HEAD `46397aa` — commit with the slice.
4. Offline≠live (H1); package-db/cabal/setup residual channels remain open.

## Decisions

| Question | Decision |
| --- | --- |
| `implementation_permitted` (FS1 only) | **true** |
| Exact edit bound | option **(a)** as `minimal_permitted_edit` |
| expectedFailure sole regression proof? | **false** (parent dual-site greens) |
| `fix_permitted` | **false** |
| rule14 / build / retry / ac6 / push | **false** |

## Next permitted action

Apply the named option-(a) production edit; update 017 tests for post-fix
dual-absolutize survival greens; keep preserve invariants. No Rule-14, build,
AC6, or push from this review.
