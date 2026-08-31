<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 253000Z stage2 det-src seed census

**Reviewer:** independent read-only subagent  
**Subject:** `2026-08-31T253000Z-0020-rev49-c3-simple-include-stage2-seed-census`  
**Goal:** 0020 Rev49  
**This package:** `2026-08-31T254000Z-0020-rev49-c3-simple-include-stage2-seed-census-review`  
**Prior:** `2026-08-31T252000Z-0020-rev49-c3-simple-include-root-frontier-review`

## Ask

Adversarially verify the stage2 det-src seed census / propagation map on
preserved outs `6i4sqadh` vs `s2cc547l`. Decide ACCEPT / ACCEPT-WITH-ERRATA /
REJECT. Decide whether `all_seeds_same_usagefile_out_remap_class` is correctly
false; whether a single minimal fix surface can be named; whether a narrowly
bounded TDD design step is justified. Preserve 252000Z errata. Do **not** open
implementation, retry, Rule-14, build, or fix.

## Independent checks (this review)

| Check | Result |
| --- | --- |
| Preserved outs | both present under `/nix/store/6i4sqadh…` and `/nix/store/s2cc547l…` |
| Subject artifacts | `conclusion.json`, `experiment-summary.json`, `classification-corrected.json`, `probe-failure-9084-showiface.json`, `seed-probe-results.json`, `README.md` present |
| Corrected histogram recount | seeds **215** / prop **56** / frontier **271**; classes **199+3+1+12=215** — matches subject |
| `all_seeds_same_usagefile_out_remap_class` | **false** (correct): pure remap 199/215 only |
| Pure remap ≥3 | `Data.Array.Base`, `Data.Array.MArray`, `Data.Binary` — iface-only diff; ABI/src equal; as_is→baseline; restore→check; neg deadbeef changes; reverse self-consistent |
| No-token ≥2 | `Data.Format`, `Data.Time.Calendar.Easter` (+Gregorian) — UsageFile `$out` token counts 0/0; as_is self-consistent; restore does **not** yield baseline; ABI differs |
| Token-but-not-sole (3) | `Encoder.hi`, `TAI.hi`, `Foreign.hi` — baseline `$out` token present; restore recovers check; as_is does **not** recover baseline; **ABI differs** |
| build/build 9084 | file magic `…d.9084…` on MonthDay/Main/Directory; `ghc-9.8.4 --show-iface` Version Wanted **9084** |
| 9084 equal-import ABI seed | `MonthDay.hi`: 8/8 imports equal; ABI+iface differ; src equal; check-out hash embeds **0** |
| 9084 unequal-import prop | `alex … Main.hi`: System.Directory `a9273969…` vs `d7d48e77…` (≥1 unequal import) |
| Subject permissions | implementation/retry/rule14/build/fix/ac6/push all **false** |
| `one-off-probe/` | only `.hs` + `compile.log`; **no** Mach-O / `.o` / `.hi` binary |
| 252000Z errata | preserved: host-ghc UUID/codesign not broadened; package-db/cabal/setup remain open |
| This review actions | No build, no AUTHORIZED write, no nix/optp edit, no push, no Rule-14 |

## Verdict

**ACCEPT-WITH-ERRATA** — det-src frontier seed census is sound for its narrow
facts; mixed seed classes correctly imply `all_seeds_same_…=false`; bound
permissions stay closed; **no** single fix surface named; **no** TDD design
step opened; root frontier still **not** closed.

| Flag | Value |
| --- | --- |
| `characterization_accepted` | **true** |
| `implementation_permitted` | **false** |
| `retry_permitted` | **false** |
| `rule14_permitted` | **false** |
| `build_permitted` | **false** |
| `fix_permitted` | **false** |
| `fix_surface_named` | **false** |
| `tdd_design_step_permitted` | **false** |
| `root_frontier_closed` | **false** |
| `ac6` | **false** |
| `push` | **false** |

## Errata (blocking for overclaim)

1. **Preserve 252000Z:** Do not broaden host-ghc UUID/codesign strip-equality
   to all stage1 tool/setup exes; do not read that proof as “tools cannot seed
   stage2.”
2. **Preserve 252000Z:** Package-db / cabal cache-config / setup channels remain
   **open** and are not assumed causal or excluded by this census.
3. **Det-src census ≠ root frontier closed.** Completing the MD5-differing
   `.p-det-optp-out-stable` `.hi` map does not close non-det-src stage2 `.hi`,
   stage1 non-hi residuals, or package-db/cabal/setup.
4. **Mixed classes block a single UsageFile/$out fix surface.** Dominant pure
   remap (199) is real and control-complete; minorities (12 no-token time;
   3 token-but-not-sole; 1 build/build 9084 ABI seed) are **not** cured by
   UsageFile/$out-only stabilization.
5. **Subject H1 is hypothesis only.** A *partial* UsageFile design target is
   not authorized as `fix_surface_named` or `tdd_design_step_permitted` from
   this review.
6. **build/build 9084 is a separate bootstrap tree** (iface version 9084;
   original 9.14 reader misclassified imports — correction accepted).

## Bound-claim disposition

| Claim | Disposition |
| --- | --- |
| Frontier 271; corrected seeds 215 / prop 56 | **ACCEPT** (FACT; recount match) |
| `all_seeds_same_usagefile_out_remap_class=false` | **ACCEPT** (FACT; 199≠215) |
| Pure remap n=199 with full UsageFile controls | **ACCEPT** (spot-check ≥3) |
| 12 self_consistent_no_out_token (time) | **ACCEPT** (spot-check ≥2) |
| 3 token-but-not-sole; ABI differs | **ACCEPT** (all 3) |
| build/build 9084: 23 prop + 1 ABI seed | **ACCEPT** (magic + show-iface) |
| Single minimal UsageFile fix covers all seeds | **REJECT** (correctly refused by subject) |
| `fix_surface_named` / TDD design open | **REJECT** (remain false) |
| Root frontier closed | **REJECT** (remain false) |
| implementation/retry/rule14/build/fix/ac6/push | **ACCEPT** (must remain false) |

## Findings

| ID | Sev | Finding |
| --- | --- | --- |
| F1 | P0 | Naming a single UsageFile/$out fix from the 199 dominant class would overclaim: 16 minority seeds + open non-hi channels remain. |
| F2 | P1 | Pure remap class well evidenced (iface-only; ABI equal; as_is/restore/neg/reverse controls). |
| F3 | P1 | time-1.15 no-token and token-but-not-sole minorities confirmed ABI-divergent and not sole-input remap. |
| F4 | P1 | build/build 9084 reclassification sound; MonthDay equal-import ABI seed + ≥1 unequal-import propagation independently verified. |
| F5 | P1 | 252000Z open channels (package-db/cabal/setup; non-host-ghc tools) still open — root frontier not closed. |
| F6 | P2 | Original 9.14 `--show-iface` misread of 9084 imports is a reader limitation, correctly corrected via ghc-9.8.4. |

## Next permitted step

Another **bounded read-only characterization** package targeting either
(a) minority seed root causes (time/haskeline ABI; build/build 9084 tree) and/or
(b) remaining open non-hi channels against stage2 causality — still with
`implementation_permitted=false`, `fix_surface_named=false`,
`tdd_design_step_permitted=false`, `root_frontier_closed=false`. **No** Rule-14,
build, retry, fix, AC6, or push from this review.
