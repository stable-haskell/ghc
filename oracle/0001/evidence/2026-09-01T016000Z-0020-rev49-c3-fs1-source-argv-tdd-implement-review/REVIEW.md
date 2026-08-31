<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 015000Z FS1 TDD design → implementation permission

**Subject:** `2026-09-01T015000Z-0020-rev49-c3-fs1-source-argv-tdd-design`  
**Tests:** `tests/provenance/test_optp_fs1_source_argv_tdd_015000Z.py`  
**This package:** `2026-09-01T016000Z-0020-rev49-c3-fs1-source-argv-tdd-implement-review`  
**Author:** Moritz Angermann <moritz@zw3rk.com>

## Verdict

**REJECT-IMPLEMENTATION-PERMISSION** — TDD design package is accepted as
design-only recording. **`implementation_permitted=false`** for FS1.
**`fix_permitted=false`**. Rule-14 / build / retry / AC6 / push remain
**false**. expectedFailure failing-first tests are **not** adequate to open
implementation.

## Findings (defect-first)

### [P0] Cabal find-module / package-db still uncharacterized

013/014 standing P0: do not implement FS1 without dual-absolutize survival
**and** Cabal find-module / package-db characterization. 015000Z encodes
dual-absolutize only partially and **defers** Cabal to
`acceptance_for_future_impl` without tests. `design.json` `fix_surface.bound`
also **drops** the 013 clause “Must not silently break Cabal find-module /
import-path resolution.” Offline≠live (H1) remains open.

### [P1] expectedFailure TDD incomplete for the implement gate

Green binding / gap / FS2 preserve are fine. The two `@expectedFailure` tests
assert a disjunctive relative **or** stable-prefix desire and a symlink
relative-with-separators case through `ghc_argv_after_transform`. Missing for
implement clearance: Cabal/find-module red or invariants; bare-filename
early-return preserve; non-`$out` absolute boundary; explicit two-site survival
contract for the production absolute-`$out` `.hs` input shape; a chosen
minimal (a) vs (b) edit bound.

### [P1] Makefile wiring mis-claimed / broken

FS1 module was appended to a **tab-indented** `native-ghc-recipe:` recipe line
nested under `cabal-install-317-provenance`. `make native-ghc-recipe` is empty
(`.PHONY` only). Not on `native-ghc-provenance` or `make check`.

## Decisions

| Question | Decision |
| --- | --- |
| `implementation_permitted` (FS1 only) | **false** |
| If true: edit bound | n/a — not opened |
| If false: blockers | Cabal characterization + bound restore; stronger dual-absolutize/boundary TDD; Makefile column-0 wiring; fresh review |
| expectedFailure adequate TDD? | **false** (for implement gate) |
| `fix_permitted` | **false** (needs separate clearance) |
| rule14 / build / retry / ac6 / push | **false** |

## Next permitted action

Extend FS1 **TDD/characterization only** (no production `nix/` edit): Cabal
find-module/import-path/package-db characterization and invariants; restore
013 Cabal clause into FS1 bound; strengthen dual-absolutize + boundaries;
repair Makefile column-0 wiring. Then fresh review for
`implementation_permitted`.
