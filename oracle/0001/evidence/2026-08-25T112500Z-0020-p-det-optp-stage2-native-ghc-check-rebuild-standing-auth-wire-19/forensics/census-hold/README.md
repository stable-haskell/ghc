<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19 hold census — population characterization (read-only)

Goal 0020 **active**. AC6 **false**. `fix_permitted` **false**.
No semantic recipe edit. No wire 20. No retry.

Evidence under `forensics/census-hold/` on top of wire-19 comparison
(`e697b4f`/`e754d22` trees). Compilers: baseline
`1jsdhs6s…/bin/ghc` (9.14) and pinned `/nix/store/fddf91s2…-ghc-9.8.4`.

## W19-ADV-P0-01 correction (FACT)

Version-mismatch / parse-failure `--show-iface` text is **never** treated
as parsed equality. Initial path heuristic left 1256 stage2 files attempted
with the wrong GHC; alternate-compiler retry recovered **all 1256**.
Final: **11367/11367 parse_ok**. Semantic rates use only successful
matching-compiler parses.

## Population `.hi` primary rates (n=11367, dyn_hi=0)

| class | count | rate |
|-------|------:|-----:|
| `flags_fingerprint_class` | 7790 | 0.6853 |
| `abi_or_src_changed` | 3577 | 0.3147 |
| `interface_hash_only` | 0 | 0 |
| `raw_only_layout` | 0 | 0 |
| `parse_failed_excluded` | 0 | 0 |

Multi-label (parse_ok): `flags_fingerprint_only_iface_stable` **3742**;
`flags_fingerprint_and_iface_hash` **4048**; `other_fields_also` **3530**;
offset-13 first-diff **5418/11367 (47.7%)** — not a majority absolute.
`Paths_*`: **23/23** parse_ok are `abi_or_src_changed`.

By location: see `hi-census-summary.json` / `hi-census-rates.md`.
Full population: `hi-census.ndjson.gz`.

## Causal isolation (FACT → UNKNOWN)

See `causal-isolation.md`. **No stable build input is falsifiably
isolated** as the cause of flags-fingerprint drift across the two
`4wma2186…` realizations. Sandbox-nonce OptP **falsified as present**.
`lib/settings` identical. Dummy/Prelude: ABI/src/opt equal, flags+iface
differ. Paths_*: ABI/src also differ.

## Mach-O / object census

Executables (35 classified): **17** uuid/codesig-only (incl. `bin/ghc`),
**14** size differs, **4** payload/codegen. `.o` (1665 complete): **1631**
payload/codegen, **34** size differs, **0** uuid-only.

## AC6 scoping rejections (FACT)

1. **LC_UUID/codesig-only remediation is not AC6-sufficient** — 11367
   `.hi` and 1665 `.o` still differ.
2. **Sandbox-nonce OptP remediation is not AC6-sufficient** — class
   absent from this pair.

## Label reconcile

See `label-reconcile.json`. Binding identities: drv `4wma2186`, launch
`901ae02`, helper `84af39af`. `baaf0ba` vs `bedccea` are both ancestors
of launch; raw logs not rewritten.

## Sufficiency for a fix proposal

Census + Mach-O expansion + P0-01 correction are **done**. Causal input
isolation remains **UNKNOWN**. Under 220000Z review gates, that is still
**insufficient** to set `fix_permitted=true`. Fresh review required.
