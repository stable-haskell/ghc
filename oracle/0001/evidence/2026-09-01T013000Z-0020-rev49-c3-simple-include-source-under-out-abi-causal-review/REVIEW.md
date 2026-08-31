<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 012000Z source_under_out → ABI causal

**Subject:** `2026-09-01T012000Z-0020-rev49-c3-simple-include-source-under-out-abi-causal`  
**This package:** `2026-09-01T013000Z-0020-rev49-c3-simple-include-source-under-out-abi-causal-review`  
**Author:** Moritz Angermann <moritz@zw3rk.com>

## Verdict

**ACCEPT-WITH-ERRATA** — Offline 9.14 `-O` restore/neg proves `source_under_out` absolute path as a causal ABI/`mi_mod_hash` input for the PathSens/CallStack fixture (**FACT**, bound to offline fixture). `same_single_mechanism_covers_both=false` / **two loci remain** **ACCEPT**. Production locus pin **ACCEPT-WITH-ERRATA** (line ranges verified; bare-filename early-return nuance). **`fix_surface_named=true`** with **two** surfaces. **`tdd_design_step_permitted=true`** (design only). Implementation / fix / retry / Rule-14 / build / AC6 / push remain **false**. Root frontier remains **open**.

## Key dispositions

| Claim | Disposition |
| --- | --- |
| `source_under_out_to_abi_causal` (offline 9.14 `-O`) | **ACCEPT** as FACT |
| Live Format/MonthDay / AC6 closure | **REJECT** (H1) |
| `same_single_mechanism_covers_both=false` / two loci | **ACCEPT** |
| Production locus pin | **ACCEPT-WITH-ERRATA** |
| Unified absolute-`$out` as FACT | **REJECT** (INFERENCE) |
| `fix_surface_named` | **true** — FS1 + FS2 |
| `tdd_design_step_permitted` | **true** (design only) |
| implementation / fix / Rule-14 / build / AC6 / push | **false** |

## Named fix surfaces

1. **FS1_L1_source_under_out_abi** (`open_mapping`) — `nix/optp_out_stable.py` `absolutize_non_optp_path_args` / `resolve_relative_source_filename` and both transform + `ghc_argv_after_transform` call sites: supply relative module path or shared stable abs prefix for `$out`-rooted `.hs` source argv (not distinct realization-`$out` abs paths). Must survive second absolutize ≈3891–3892.
2. **FS2_L2_usagefile_include** (`already_present_preserve`) — `stabilize_out_rooted_includes_and_outdirs`: already relative SHADOW for `$out` `-I`; named so FS1 is not assumed to cover UsageFile/iface.

## Next permitted step

Bounded **TDD design** package for FS1 (failing regression tests / design record) plus FS2 preserve assertions. No production edit, Rule-14, build, AC6, push, or goal-criteria change.
