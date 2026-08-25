<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19 flags-fp — 014500Z cause-identification adversarial review

Cleared-context read-only review of whether
`2026-08-26T014500Z-0020-wire19-flags-fp-wrapper-boundary-replay/`
identifies the Dummy flags-fp causal input and whether the coordinator may
keep `fix_permitted=true` for a **bounded** includes/`$out` stabilization
**design**. Base HEAD `cee3899` (descendant of evidence commit `28a0cd6`).
No recipe/nix/helper edit. No wire 20. No standing-auth retry. No push.

## Verdict

**Yes — keep `fix_permitted` true for bounded design only.** 014500Z
reproduces Dummy `d5aff65c…→ad5e2fcd…`, falsifies Rev41 wrap as the
differentiator, and names `fingerprintDynFlags` **includes** whose absolute
strings embed realization `$out` via Cabal `-I$out/…` and `-outputdir`
family (outdir alone and `-I` alone fail; both succeed). `retry_permitted`
and `wire20_permitted` stay **false**. AC6 remains **false**. No recipe
edit authorized by this review.

| Gate | Value |
|------|--------|
| AC6 | **false** |
| `fix_permitted` | **true** (bounded includes/`$out` design only) |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |
| `cause_claimed` (Dummy) | **true** (supported) |
| `wire19_dummy_pair_reproduced` | **true** |
| `wire19_prelude_pair_reproduced` | **false** (does not drop Dummy naming below bar) |
| `wrapper_boundary_verdict` | **falsified_as_differentiator** (supported) |

## Adversarial Q&A (labels)

1. **Dummy FPs reproduced?** **FACT:** yes — `controls/one-var.json` C5,
   `controls/path-subset.json` `outdir_plus_I`, and
   `micro/ctrl_odir_string_{base,check}.iface.txt` show
   `d5aff65cbc0bec99e0c427408e493e15` /
   `ad5e2fcd4a885e8dd6d8f3d6b5661d54`.
2. **Named member falsifiably causal?** **FACT:** hashed member is
   includes/`includePaths` with `$out` prefixes. **FACT:** both `-I` and
   outdir family remaps are necessary for the check FP.
   **INFERENCE:** `setStubDir(-outputdir)` as the precise GHC API that
   injects outdir into includes (iface shows outdir-shaped include paths;
   call site not instrumented here). Not overclaimed enough to revoke
   design permission.
3. **Path-subset outdir-alone / I-alone fail, both succeed?** **FACT:**
   `outdir_family` → `bb55f695…` (no check); `outdir_plus_I` →
   `ad5e2fcd…` (check). **FACT:** I-alone failure is in
   `controls/strict-one-var.json` `C5c_I_flags_only_dummy_check` →
   `294ea9b1…` (and `path-subset` `I_plus_i` same FP); path-subset has no
   case literally named `I_alone`.
4. **Rev41 wrap falsified?** **FACT:** yes —
   `baseline.final.argv.txt` ≡ `check_evidence_faithful.final.argv.txt`;
   wrap scripts byte-identical; `-optP` relative, no sandbox nonce.
5. **Permissions?** **FACT/INFERENCE:** `fix_permitted=true` justified
   for bounded design; `retry_permitted`/`wire20_permitted` correctly
   false until a failing-first tested fix.
6. **Critical/high blocking design?** **INFERENCE:** none. P1 hygiene and
   design constraints only (see `findings.json`).
7. **Prelude unreproduced weaken Dummy naming?** **INFERENCE:** no —
   Dummy pair + named includes suffice for Dummy cause naming and design
   authorization. Prelude remains an open verification obligation for any
   fix before retry/AC6.

## Continuity

012500Z held cause UNKNOWN / `fix_permitted` false after LBI recovery
without FP match. 014500Z closes the Dummy isolation gap that 012500Z
required.

## Finding counts

- P0 / critical: **0**
- P1 / high: **2** (non-blocking for design; constrain fix scope / evidence hygiene)
