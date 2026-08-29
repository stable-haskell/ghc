<!-- SPDX-License-Identifier: Apache-2.0 -->
# D11 — Decoded .hi show-iface characterization (rrrvffhf vs mbc1anad)

Goal 0020 AC6. Read-only. Reuses committed `show-iface-deep` dumps and
`hi-census-summary.json`. No new observer, clearance framework, or heavy build.

## Pin / outs (FACT)

| Side | Store path |
|------|------------|
| Baseline | `…/rrrvffhfj1mcdsxc4bbnaz6d5p4h3l0w-ghc-jvm-native-oracle-9.14` |
| Check | `…/mbc1anadgvqxnf2rpl25cxp9rzwq3njm-ghc-jvm-native-oracle-9.14` |

## Method

Strip decl fingerprint hex lines and Self-Recomp/ABI header hash lines from
existing show-iface text; normalize `/nix/store/<32>-`; classify remaining diffs.

## Leading cause characterization (FACT + labeled hypotheses)

**Smallest falsifiable observable:** `.hi` fingerprint/hash fields drift while
printed Core bodies match after that strip. Stage1 representative: **flag hash
only**. Stage2/lib representative: **ABI/interface/orphan-like** header drift
plus **imported usage fingerprint** body cascade (src/flags equal). Paths
special case: ABI+src+iface with equal printed Core; check src ≠ preserved
`.hs` MD5 (D6/D7).

**Not supported as leading:** embedding of check-out `mbc1anad` in representative
dumps; sandbox-nonce OptP class; Cabal post-iface Paths rewrite (D9a).

## Gates

`fix_permitted` / `retry` / `wire20` / AC6 / heavy build: **false**. Causal
DynFlags/orphan/decl fingerprint input still unnamed.

## Artifacts

- `d11-summary.json`
- Generator: `../run_diagnostics_d11.py` (repo-relative: `run_diagnostics_d11.py`)
