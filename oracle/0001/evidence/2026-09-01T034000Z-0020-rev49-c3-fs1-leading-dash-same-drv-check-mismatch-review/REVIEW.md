<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 033000Z leading-dash same-drv `--check` MISMATCH

**Reviewer:** independent read-only subagent (coordinator-verified)  
**Subject:** `2026-09-01T033000Z-0020-rev49-c3-fs1-leading-dash-same-drv-nix-build-check-package`  
**Goal:** 0020 Rev49  
**This package:** `2026-09-01T034000Z-0020-rev49-c3-fs1-leading-dash-same-drv-check-mismatch-review`

## Ask

Accept or reject the harvested same-drv `--check` MISMATCH after leading-dash
first realization, and decide only whether a bounded read-only root-frontier
characterization is the next permitted step. Do **not** open implementation,
retry, Rule-14, build, or fix.

## Independent checks (this review)

| Check | Result |
| --- | --- |
| Live HEAD (at review) | `449790d20ec4836e1049ea0186511b7eb0ff10a4` (Moritz; 032 clearance tip) |
| Authorizing impl | `f940e27a0cbea46574c0e1b01389cb7d8c17b1f4` — ancestor of HEAD |
| Package | `2026-09-01T033000Z-0020-rev49-c3-fs1-leading-dash-same-drv-nix-build-check-package` |
| Clearance | `2026-09-01T032000Z-0020-rev49-c3-fs1-leading-dash-same-drv-check-clearance` — consumed once |
| drv | `/nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv` — **exists** |
| baseline | `/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14` — **present** (`bin/ghc`) |
| check scratch | `/nix/store/r6za2zfbif1ig8ad73l9cy9dk6yljy5f-ghc-jvm-native-oracle-9.14` — **present** (`bin/ghc`) |
| AUTHORIZED | `AUTHORIZED.consumed` present; mode same-drv `--check`; attempt_count 1 |
| attempt-consumed | `attempt_index=1`; binds 032000Z + `lpz9ppiv…` |
| Exit / wall | `nix_exit=1`; wall `2357.60958425`; supervisor raw `CHECK_FAILED` → corrected `MISMATCH` |
| Failure excerpt | Nix: derivation may not be deterministic; output `6zcyg977…` differs |
| Package census | 6023 md5 differ / 20457 equal across 26480 common files; 5681 `.hi` differ / 7899 equal |
| Stage facts | stage1 `.hi` differ **0** (4250 equal); stage1 `.o`/`.a` differ **0**; stage1 non-hi differ **88**; stage2 `.hi` differ **4270** |
| Hypothesis label | `stage2_abi_iface_propagation_with_stage1_hi_o_a_byte_equal` — careful; **still** overclaims if read as all-stage1-equal |
| Leading-dash (`f940e27`) | Cleared first-realization happy `../-include` failure; **did not** close same-drv nondeterminism on NEW drv `lpz9ppiv…` |
| Residual class | Same C3 class as simple-include check (250000Z): stage2 iface propagation; stage1 `.hi`/`.o`/`.a` byte-equal; 88 stage1 non-hi open |
| Review gate | `review-596`; **16** commits since; not due (due at 50) |
| This review actions | No build, no AUTHORIZED write, no implementation edit, no push, no Rule-14, no second `--check` |

## Verdict

**ACCEPT-WITH-ERRATA** — mismatch harvest is sound and accepted; residual class
hypothesis accepted with explicit open-frontier errata (88 stage1 non-hi).

| Permission | Value |
| --- | --- |
| `mismatch_accepted` | **true** |
| `implementation_permitted` | **false** |
| `retry_permitted` | **false** |
| `rule14_permitted` | **false** |
| `build_permitted` | **false** |
| `fix_permitted` | **false** |
| `root_frontier_characterization_permitted` | **true** |
| `ac6` | **false** |
| `push` | **false** |

## Errata (blocking for any “stage1 closed” or “leading-dash closed nondeterminism” reading)

1. **Do not claim all stage1 equal.** Only stage1 `.hi` and stage1 `.o`/`.a` are
   shown byte-equal. `nonhi_differ_by_stage.stage1 = 88` remains.
2. Hypothesis name is **scoped carefully**, but still **overclaims** if treated as
   closing stage1 entirely. Keep the 88 stage1 non-hi as an open frontier.
3. Prefer residual stage2 `.hi` mass **4270** over path-prefix samples that undercount.
4. **Package-db / non-`$out` absolute `-I` UsageFile residual stays open** and is
   **not** assumed causal for this mismatch.
5. Leading-dash rebase preserve (`f940e27`) did **not** close same-drv
   nondeterminism on NEW drv `lpz9ppiv…` — same residual class as simple-include C3.

## Findings

| ID | Sev | Finding |
| --- | --- | --- |
| F1 | P0 | Do not treat careful hypothesis / leading-dash success as closing stage1 or same-drv nondeterminism — 88 stage1 non-hi remain; no fix surface from this harvest alone. |
| F2 | P1 | Dominant residual mass remains stage2 `.hi` (4270) with stage1 `.hi`/`.o`/`.a` equal — same C3 class as simple-include check. |
| F3 | P1 | Next: bounded read-only characterization of the 88 stage1 non-hi and stage2 seed/propagation split on preserved outs only. |
| F4 | P2 | Package-db residual remains open; not proven causal here. |
| F5 | P2 | Supervisor raw `CHECK_FAILED` → corrected `MISMATCH` via determinism signature; does not invalidate mismatch. |

## Next permitted step

Bounded **read-only** root-frontier characterization on preserved baseline
`6zcyg977…` and check `r6za2zfb…`: stratify the 88 stage1 non-hi and the stage2
seed vs propagation split. **No** implementation, retry, Rule-14, build, fix,
AC6, or push.
