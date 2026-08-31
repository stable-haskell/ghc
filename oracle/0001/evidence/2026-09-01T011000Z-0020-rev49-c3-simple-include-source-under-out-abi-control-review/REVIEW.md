<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 010000Z source_under_out ABI control

**Subject:** `2026-09-01T010000Z-0020-rev49-c3-simple-include-source-under-out-abi-control`  
**This package:** `2026-09-01T011000Z-0020-rev49-c3-simple-include-source-under-out-abi-control-review`

## Verdict

**ACCEPT-WITH-ERRATA** — Unique/iface nondeterminism correctly **not** established while `source_under_out` remains unexcluded; Format/host MonthDay zero-UsageFile + ABI diff forces a non-UsageFile ABI explanation; Encoder/Foreign UsageFile restore/neg is causal for **iface_hash** only; unified absolute-`$out` accepted as **INFERENCE** (not FACT); `fix_surface_named=false`; `tdd_design_step_permitted=false`; all impl/retry/Rule-14/build/fix/ac6/push **false**.

## Key dispositions

| Claim | Disposition |
| --- | --- |
| Unique not established / source_under_out unexcluded | ACCEPT |
| Format/MonthDay zero-UsageFile forces non-UsageFile ABI | ACCEPT |
| Encoder/Foreign UsageFile causal for iface not ABI | ACCEPT |
| Unified absolute-$out as one pre-hash problem | ACCEPT as INFERENCE only |
| `fix_surface_named` / TDD design open | REJECT (remain false) |

## Next permitted step

Bounded read-only causal control: prove or falsify `source_under_out` as ABI/`mi_mod_hash` input with restore/neg discipline comparable to UsageFile→iface. Keep naming/TDD/impl closed. No Rule-14/build/AC6/push.
