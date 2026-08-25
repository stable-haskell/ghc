<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19 flags-fp — 011500Z LBI argv capture sufficiency review

Cleared-context read-only review of whether
`2026-08-26T011500Z-0020-wire19-flags-fp-lbi-argv-capture/`
identifies the wire-19 flags-fingerprint causal input (reproduce at
least one observed Dummy/Prelude FP and name the differing
member/value) and permits `fix_permitted` / `retry_permitted` /
wire 20. Base HEAD `20b4537` (includes evidence commit `d395136`).
Recipe/semantics untouched. No wire 20. No standing-auth retry. No
live fix proposed.

## Verdict

**No. LBI argv recovery is not causal isolation.** Cabal
`LocalBuildInfo` render recovers ordered ghc-prim/base argv, but
baseline≡check (both embed out `1jsdhs6s…`), Dummy `-ohi` repro FP
`819089a1…` matches neither wire-19 Dummy `d5aff65c…` nor
`ad5e2fcd…`, and no differing hashed member/value is named.
`causal_isolation_status` remains UNKNOWN. `cause_claimed` remains
false. `fix_permitted`, `retry_permitted`, and `wire20_permitted`
stay false.

| Gate | Value |
|------|--------|
| AC6 | **false** |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |
| `cause_claimed` | **false** |
| `causal_isolation_status` | **unknown** |
| `lbi_argv_recovered` | **true** (≠ compile-time cause) |
| `wire19_fps_reproduced` | **false** |
| `differing_member_named` | **false** |
| `census_done` | **true** (unchanged) |
| `algorithm_traced` | **true** (unchanged) |
| `p1_closed` | **true** (001500Z characterization; unchanged) |

LBI recovery without reproduced wire-19 FP + named differing member
is not falsifiable isolation. No Goal/ADR exception allows a fix
while the cause is unknown.

## 220000Z `must_be_true_before_fix_proposal` disposition

| # | Requirement | Now |
|---|-------------|-----|
| 1 | Population `.hi` semantic-class census with rates | **true** (231000Z) |
| 2 | Falsifiable isolation of the build input that changes flags FP across two `4wma2186…` realizations | **false** (UNKNOWN; LBI identical; FPs unreproduced; member unnamed) |
| 3 | Explicit rejection that UUID/codesig-only or sandbox-nonce OptP alone would satisfy AC6 | **true** (unchanged) |
| 4 | No version-error / parse-failure show-iface treated as equality | **true** (unchanged) |
| 5 | Coordinator sets `fix_permitted` only after 1–4 | **false** (blocked by #2) |

## Confirmed (FACT)

1. HEAD `20b453733a6a87980abd92cb45ffc0e3c5f350c4`; `d395136` (011500Z
   evidence) is an ancestor. SHA256SUMS under 011500Z all verify
   (35/35 OK).
2. 011500Z `conclusion.json`: `lbi_argv_recovered=true`,
   `baseline_check_lbi_argv_identical=true`,
   `wire19_fps_reproduced=false`, `cause_claimed=false`,
   `differing_member_named=false`, `fix_permitted=false`,
   `retry_permitted=false`, `wire20_permitted=false`, `ac6=false`,
   `exact_argv_is_compile_time=false`.
3. Independent `cmp`: `captures/baseline/ghc-prim.argv.txt` ≡
   `captures/check/ghc-prim.argv.txt` (SHA-256
   `0481c6e9…`); `captures/baseline/base.argv.txt` ≡
   `captures/check/base.argv.txt` (SHA-256 `82d3d5ce…`). Both sides
   embed only `1jsdhs6s…` paths; no `vpfkzw57…` in check argv.
4. `micro/repro-results.json`: `any_wire19_match=false`;
   `matched_wire19` Dummy/Prelude base/check all empty. Reproduced
   ohi FP `819089a15d9213726f8fe1d840a606ef` ≠ wire-19 targets
   `d5aff65c…` / `ad5e2fcd…` / `11e6bb7c…` / `91ff9e96…`. Writable-
   outdir FP `05bcb696…` also unmatched. Confirmed in
   `micro/dummy_from_lbi_argv-ohi.iface.txt`.
5. `setup-config` SHA-256 differs baseline vs check (tooling-
   inventory), yet `componentGhcOptions`/`renderGhcOptions` argv is
   identical — further proof that preserved-LBI render does not
   surface the flags-fp drift.
6. `docs/progress/index.html` current gate: 011500Z LBI recovered;
   still no FP match; journey current step is this review; badges
   `fix_permitted false` / no retry.
7. Goal 0020 remaining uncertainty and `docs/adr/` search: no
   exception authorizing `fix_permitted` without reproduced FP +
   named cause. Standing-auth retry (AGENTS.md §14) remains gated on
   a tested bounded fix — not unlocked here.

## Distinguishing LBI recovery from compile-time causal identification

| Concept | Status after 011500Z |
|---------|----------------------|
| Cabal LBI deserialize + renderGhcOptions argv | **Recovered** (ghc-prim 32 / base 35) |
| baseline≡check LBI argv | **True** (both `1jsdhs6s…`) |
| Exact compile-time argv for both realizations | **Not recovered** (`exact_argv_is_compile_time=false`) |
| Observed wire-19 Dummy/Prelude FPs reproduced | **False** |
| Named differing member/value between realizations | **False** |
| Named causal input between `1jsdhs6s…` and `vpfkzw57…` | **UNKNOWN** |

## Not authorized (INFERENCE)

- Treating “argv recovered from LBI” as isolation would conflate a
  post-build serialization render with naming the mutable compile-time
  DynFlags input on the two `4wma2186…` realizations.
- Sandbox/`$out` path hypothesis remains the leading unproven
  candidate from 001500Z; 011500Z does not prove it.
- W19-ISO-ADV-P0-01 / W19-ADV-P0-02 / W19-HOLD-ADV-P0-01 /
  W19-CAUSE-ADV-P0-01 remain open for fix authorization.
- `retry_permitted` and `wire20_permitted` stay false.

## Labels

- **FACT:** HEAD/ancestry; 011500Z self-report UNKNOWN; SHA256SUMS OK;
  LBI argv recovered and baseline≡check; no wire-19 FP match;
  differing member unnamed; progress gate; no Goal/ADR exception.
- **INFERENCE:** UNKNOWN cause still blocks `fix_permitted`; LBI
  recovery without FP match is not isolation.
- **HYPOTHESIS:** none newly adopted; compile-time sandbox/`$out`
  path class remains unproven as wire-19 cause.
