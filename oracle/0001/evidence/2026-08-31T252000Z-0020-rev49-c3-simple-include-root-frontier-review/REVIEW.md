<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 251000Z root-frontier characterization

**Reviewer:** independent read-only subagent  
**Subject:** `2026-08-31T251000Z-0020-rev49-c3-simple-include-root-frontier-characterization`  
**Goal:** 0020 Rev49  
**This package:** `2026-08-31T252000Z-0020-rev49-c3-simple-include-root-frontier-review`  
**Prior:** `2026-08-31T250000Z-0020-rev49-c3-simple-include-same-drv-check-mismatch-review`

## Ask

Adversarially verify the bound characterization claims on preserved outs
`6i4sqadh` vs `s2cc547l`. Decide ACCEPT / ACCEPT-WITH-ERRATA / REJECT.
Do **not** open implementation, retry, Rule-14, build, or fix.

## Independent checks (this review)

| Check | Result |
| --- | --- |
| Subject package | present; conclusion/summary/enumeration/macho/seed/probes coherent |
| Live HEAD | `7aab5c709bc0d13577e69946db7a42aa8dd9a069` (unchanged; harvest of mismatch) |
| Stage1 non-hi n | **88** files; class sum 63+9+2+4+10 = **88** — matches F1 |
| Stage1 precision | Package correctly limits equality to `.hi`/`.o`/`.a` (F2); does not claim all stage1 equal |
| Token symmetry (88) | **0** files embed check-hash on either out; `token_only_true=0`; base/check token counts identical per file |
| Stage1 host ghc | Both outs embed baseline hash **219×**, check hash **0**; `codesign --remove` + LC_UUID zero ⇒ byte-equal (F4/F5) |
| Strip proof scope | UUID/codesign equality demonstrated for **host ghc only** — not for the other 9 `stage1_tool_exe` or 2 `stage1_setup_exe` |
| e4 wrapper | `e4-host-ghc/bin/ghc` byte-equal (F3) |
| Earliest stage2 seed | `Data/Array/Base.hi`; `n_imports=47`; **all** import iface-hashes equal; iface differs; abi/src equal |
| Probe as-is | `baseline_consistent=True`; `check_as_is_matches_stored_check=False`; `restore_matches_stored_check=True`; `neg_subst_matches_stored_check=False`; check UsageFile baseline_hash_n=3 / check_hash_n=0 |
| Reverse rewrite | Equal-length baseline→check on 3 sites restores `check_as_is_matches_stored_check=True` — matches 180000Z/200000Z UsageFile/$out self-ref + Nix remap pattern |
| Package-db | 4 files classified; residual **open_not_assumed_causal** (H2) — accepted |
| Permissions in subject | implementation/retry/rule14/build/fix/ac6/push all **false** |
| This review actions | No build, no AUTHORIZED write, no nix/optp edit, no push, no Rule-14 |

## Verdict

**ACCEPT-WITH-ERRATA** — characterization package is sound for its narrow facts;
bound permissions stay closed; root frontier is **not** closed; no fix surface named.

| Flag | Value |
| --- | --- |
| `characterization_accepted` | **true** |
| `implementation_permitted` | **false** |
| `retry_permitted` | **false** |
| `rule14_permitted` | **false** |
| `build_permitted` | **false** |
| `fix_permitted` | **false** |
| `fix_surface_named` | **false** |
| `root_frontier_closed` | **false** |
| `ac6` | **false** |
| `push` | **false** |

## Errata (blocking for overclaim)

1. **Do not read I1 as “stage1 tools cannot seed stage2.”** UUID/codesign
   strip-equality shows the *metadata class of the differing bytes* in host
   `ghc`. It does **not** prove absence of every other stage1 non-hi channel
   (package-db, cabal cache/config, setup exes, build logs) as a possible
   stage2 seed of some other kind.
2. **Tool-exe generalization is over-scoped.** Token symmetry (baseline hash
   only in both outs) holds for the enumerated tool binaries and supports
   “no *divergent* `$out` token between outs.” Codesign+UUID-zero equality is
   proven only for host `ghc`, not for all 10 `stage1_tool_exe` / 2 setup exes.
3. **Narrow claim that is accepted:** stage1 tool exe diffs do **not** seed
   baseline-vs-check *divergent UsageFile `$out` tokens* via embedded store
   hashes (both outs carry the same baseline hash; check hash absent).
4. **Package-db residual remains open** and is not assumed causal.
5. **Seed census incomplete.** Earliest equal-import differing `.hi` is
   characterized; I3 correctly notes this package does not census all seeds.
   Dominant 5682 `.hi` residual remains a hypothesis (H1), not a closed proof.
6. **Root frontier not closed.** Prefer another bounded design/characterization
   package before naming any implementation permission.

## Bound-claim disposition

| Claim | Disposition |
| --- | --- |
| 88 stage1 non-hi classified; only `.hi`/`.o`/`.a` equal | **ACCEPT** (FACT) |
| Stage1 ghc: both outs baseline-hash only; strip ⇒ equal | **ACCEPT** (FACT; host ghc) |
| Therefore tool exe diffs do not seed divergent UsageFile `$out` tokens | **ACCEPT-WITH-ERRATA** (narrow token claim OK; do not broaden to “tools cannot seed stage2”) |
| Earliest stage2 seed `Data.Array.Base.hi`; deps equal; 180000Z/200000Z probe pattern | **ACCEPT** |
| Package-db residual open, not assumed causal | **ACCEPT** |
| implementation/retry/rule14/build/fix/ac6/push all false | **ACCEPT** (must remain false) |

## Findings

| ID | Sev | Finding |
| --- | --- | --- |
| F1 | P0 | I1 wording can be misread as closing all stage1→stage2 tool seeding; errata required before any design permission. |
| F2 | P1 | Host-ghc Mach-O UUID/codesign class + shared baseline-hash embed is well evidenced; other tool/setup binaries lack strip proof. |
| F3 | P1 | Earliest stage2 seed matches established UsageFile/$out self-ref + Nix scratch→canonical remap (180000Z/200000Z controls). |
| F4 | P1 | Root frontier remains open: package-db, cabal cache/config, setup_exe, incomplete seed census. |
| F5 | P2 | `token_only_true=0` across 88 is consistent with non-token residual in stage1 non-hi; not a causality proof for stage2. |

## Next permitted step

Another **bounded read-only design/characterization package** that either
(a) extends UUID/codesign (or equivalent) class proof to remaining stage1
tool/setup exes and stratifies non-tool non-hi channels against stage2 seed
causality, or (b) completes a seed census / propagation map sufficient to name
a single fix surface — still with
`implementation_permitted=false` until a later review. **No** Rule-14, build,
retry, fix, AC6, or push from this review.
