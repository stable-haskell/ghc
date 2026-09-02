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

## Superseded — 2026-09-02T12:13:00Z

This review's acceptance of "retract 255000Z H1 Unique/iface nondeterminism"
(and its "forbidden: reasserting Unique/iface nondeterminism" item) is
**superseded, not deleted**. Both this review and its subject compared a
`nix-build` output to a `nix-build --check` output; that instrument was
later shown (`oracle/0001/evidence/2026-09-02T010000Z-0020-phase0-ac6-check-unsoundness/`)
to manufacture spurious self-referential differences on this host. A
delete-and-rebuild — immune to that mechanism — done as part of an
adversarial review dated 2026-09-02 came back negative and identified a
real, source-verified Unique-order-dependent defect
(`compiler/GHC/Tc/Gen/Export.hs:663`, `Ord Name` via `nonDetCmpUnique`)
independent of any `$out` path string. 255000Z's H1 is restored. See
`oracle/0001/evidence/2026-08-31T255000Z-…/conclusion.json`
`correction_2026-09-02` for full detail. All other dispositions in this
review are unaffected.
