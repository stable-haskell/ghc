<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 255000Z minority-root characterization

**Reviewer:** independent read-only subagent  
**Subject:** `2026-08-31T255000Z-0020-rev49-c3-simple-include-minority-root-characterization`  
**Goal:** 0020 Rev49  
**This package:** `2026-08-31T256000Z-0020-rev49-c3-simple-include-minority-root-review`  
**Prior:** `2026-08-31T254000Z-0020-rev49-c3-simple-include-stage2-seed-census-review`

## Verdict

**ACCEPT-WITH-ERRATA** — 16 covered; **5** independent / **11** prop-or-mixed evidenced;
earliest-input classes accepted; CANDIDATE_A/B remain **unauthorized**;
`fix_surface_named=false`; `tdd_design_step_permitted=false`; all impl/retry/Rule-14/build/fix/ac6/push **false**; root frontier **not** closed.

## Key independent checks

- Recount 5/11 matches subject; all independents have `n_unequal_usage_imports=0`.
- Live md5 + `--show-iface`: Format, host MonthDay, 9084 MonthDay, Encoder, Foreign — equal `.o`, equal usage-imports, ABI/iface differ.
- Easter/Gregorian/Format.Internal/TAI — unequal usage-imports confirmed.
- Encoder/Foreign dual token+ABI coherent with 253000Z restore/neg; package-local tmp-controls compile failed (inherit 253).
- Package-db/cabal/setup remain open; host-ghc UUID/codesign not broadened.

## Errata

1. Do not broaden host-ghc UUID/codesign (252000Z).
2. Package-db/cabal/setup open; F10 is not causal exclusion.
3. Stating candidates ≠ `fix_surface_named`.
4. No single surface covers all 16; extended independents widen A.
5. Do not open TDD/impl as closing AC6/minorities.
6. Encoder import count 15→16 bookkeeping only.
7. Minority characterization ≠ root frontier closed.

## Next permitted step

Bounded read-only locus-pinning and/or open-channel stratification; keep
`fix_surface_named=false`, `tdd_design_step_permitted=false`. No Rule-14/build/retry/fix/AC6/push.
