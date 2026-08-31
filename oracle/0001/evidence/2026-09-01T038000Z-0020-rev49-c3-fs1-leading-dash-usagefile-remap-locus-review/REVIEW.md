<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 037000Z UsageFile remap locus pin

## Mandate

Cleared-context review of
`oracle/0001/evidence/2026-09-01T037000Z-0020-rev49-c3-fs1-leading-dash-usagefile-remap-locus/`.
Prior `036000Z` left `fix_surface_named=false` and
`tdd_design_step_permitted=false`, permitting only further control/locus
characterization. This review must decide whether a **partial** fix surface for
the **199 UsageFile remap seeds only** is now named, and whether a **TDD design
step** is permitted. Production edits, implementation, fix, retry, Rule-14,
build, AC6, and push remain forbidden unless evidence forces otherwise (it does
not).

## Independent checks (performed; summaries not trusted alone)

1. **Outs present.** Both store paths exist:
   - baseline `/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14`
   - check `/nix/store/r6za2zfbif1ig8ad73l9cy9dk6yljy5f-ghc-jvm-native-oracle-9.14`

2. **Spot-check ≥3 remap `.hi`.** Live `--show-iface` on sample members:
   - `array` `Data/Array/Base.hi`: absolute
     `.../lib/rts-1.0.3/include/{MachDeps,ghcautoconf,ghcversion}.h` plus relative
     `.p-det-optp-out-stable/.../cabal_macros.h`.
   - `binary` `Data/Binary.hi`: absolute `ghcversion.h` under `rts-1.0.3/include`
     plus relative `cabal_macros.h`.
   - `bytestring` `.../Prim/Internal.hi`: absolute rts triple plus relative
     `include/bytestring-cpp-macros.h` and relative `cabal_macros.h`
     (`n_usage=5`). Check-out `.hi` embeds **baseline** store hash in absolute
     UsageFile strings while stored iface hash differs — matches remap story.

3. **package.conf / include trees.** `rts-1.0.3.conf` `include-dirs` points at
   `.../lib/rts-1.0.3/include`. That tree has `ghcversion.h`, `ghcautoconf.h`,
   `MachDeps.h`. `rts-headers-1.0.3` include tree does **not** contain those
   three headers (only `rts/` and `stg/` administrative headers). L1
   `inject_rts_headers_shadow_include` is therefore not the 199 channel.

4. **Offline controls.** `controls/offline-control-results.json`:
   `all_controls_true=true`; recomputed `all(controls.values())==True` over 11
   controls. Confound arm records absolute forced `-include .../rts-1.0.3/include/ghcversion.h`
   even under relative `-I` (`has_absolute_include_ghcversion=true`).

5. **Restore probe.** `probe/restore-rep.json`:
   `restore_matches_stored_check=true` and
   `check_as_is_matches_stored_baseline=true` (representative `Base.hi`).

6. **Explicit noncoverage.** Stated in README, `locus-pin.json` locus block,
   `experiment-summary.json`, and `conclusion.json`: **34** minority /
   non-remap seeds and **88** stage1 non-hi channels are out of scope.

7. **Subject scope.** Package is docs/evidence only (scripts, JSON, probe HS,
   README). Subject self-flags `did_not_edit_production_tests_oracles_or_goal_criteria`
   and keeps `fix_surface_named=false` / `tdd_design_step_permitted=false` for
   this review to decide. No production/tests/oracle/goal criteria edits are
   part of the subject. SHA256SUMS verify for listed files.

## Locus assessment

The 199 remap seeds share a single pre-`mi_iface_hash` input channel: GHC
records absolute `$out/.../lib/rts-1.0.3/include/...` UsageFiles via package
`rts` include-dirs and/or the forced absolute `-include ghcversion.h`. Relative
SHADOW package-local includes already record relatively and **coexist** with
those absolute rts paths; they do not explain the remap. Offline equal-length
root controls separate absolute `-I` (absolute probe UsageFile; unequal iface
across roots) from relative `-I`/`-optP`/cwd-shadow/symlink (relative probe;
equal iface). The restore probe shows Nix `--check` rewrites scratch→canonical
hash tokens inside written UsageFile strings after the iface hash was computed
against scratch.

Census: every one of 199 records absolute `ghcversion.h` under `rts-1.0.3`;
zero absolute non-`rts-1.0.3` UsageFiles. Extra abs basenames
(`ghcplatform`×2, `Signals`×1) remain under the same include tree.

## Decision

**Named partial fix surface (199 only):**

> `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

This surface does **not** cover the **34** minorities or the **88** stage1
non-hi channels. Naming it does **not** authorize production edits,
implementation, or a fix. A separate design+TDD acceptance is required before
`implementation_permitted` / `fix_permitted` may become true.

Therefore:

| bit | value |
| --- | --- |
| `fix_surface_named` | **true** (scoped string above) |
| `tdd_design_step_permitted` | **true** (design/TDD against that surface only) |
| `implementation_permitted` | false |
| `fix_permitted` | false |
| `retry_permitted` | false |
| `rule14_permitted` | false |
| `build_permitted` | false |
| `ac6` | false |
| `push` | false |
| `root_frontier_closed` | false |

## Errata (non-blocking)

1. Subject `SHA256SUMS` omits `controls/run.stderr` (present on disk; empty or
   unused). Does not affect locus facts.
2. `n_all_abs_are_rts_triple=196` vs 199: three seeds also record other abs
   headers still under `rts-1.0.3/include` (`ghcplatform`/`Signals`). Correctly
   still on the same channel; do not over-read “triple” as the only basename.
3. Bookkeeping: subject `recorded_at_utc` (2026-08-31) vs package-id calendar
   day `2026-09-01` — same campaign pattern as prior packages; not material.

## Verdict

**ACCEPT-WITH-ERRATA.** Characterization under 036000Z auth is sound. Partial
fix surface for the 199 is now named; TDD design step is permitted for that
surface only. Root frontier remains open. No AC6, no push, no implementation.
