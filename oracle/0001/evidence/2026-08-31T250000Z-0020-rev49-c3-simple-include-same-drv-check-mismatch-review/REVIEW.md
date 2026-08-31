<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 241000Z simple-include same-drv `--check` MISMATCH

**Reviewer:** independent read-only subagent  
**Subject:** `2026-08-31T241000Z-0020-rev49-c3-simple-include-same-drv-nix-build-check-package`  
**Goal:** 0020 Rev49  
**This package:** `2026-08-31T250000Z-0020-rev49-c3-simple-include-same-drv-check-mismatch-review`

## Ask

Accept or reject the harvested same-drv `--check` MISMATCH after simple-include
first realization, and decide only whether a bounded read-only root-frontier
characterization is the next permitted step. Do **not** open implementation,
retry, Rule-14, build, or fix.

## Independent checks (this review)

| Check | Result |
| --- | --- |
| Live HEAD | `7aab5c709bc0d13577e69946db7a42aa8dd9a069` (Moritz; harvest of this mismatch) |
| Authorizing impl | `ccb655165d6bf59bdeb97162966cded3839b242d` — ancestor of HEAD |
| Package | `2026-08-31T241000Z-0020-rev49-c3-simple-include-same-drv-nix-build-check-package` |
| drv | `/nix/store/rjvmwlzf7cmcp0vkvjpvmmf03v25k644-ghc-jvm-native-oracle-9.14.drv` — **exists** |
| baseline | `/nix/store/6i4sqadhsr8vp0w68kw8asaxqbmrw863-ghc-jvm-native-oracle-9.14` — **present** |
| check scratch | `/nix/store/s2cc547lzcy2l2i475s6zh375jnv7bh1-ghc-jvm-native-oracle-9.14` — **present** |
| AUTHORIZED | `AUTHORIZED.consumed` present; mode `same_drv_nix_build_check`; attempt_count 1 |
| Exit / wall | `exit=1`; wall `3223.0s` (12:27:03Z → 13:20:46Z); supervise `done exit=1 stop=completed` |
| Failure excerpt | Nix reports drv `rjvmwlzf7c…` may not be deterministic; baseline `6i4sqadh…` differs |
| Comparison (package) | 6019 md5 differ / 20495 equal; 5682 `.hi` differ / 7903 equal |
| Independent census (regular files) | stage1 `.hi` differ **0** / equal **4252**; stage1 `.o`/`.a` differ **0**; `nonhi_differ_by_stage.stage1` **88**; stage2 `.hi` differ **4271** |
| Symlink accounting | 26490 regular + 24 symlinks = 26514 package file count; not material to residual class |
| Hypothesis label | `stage2_abi_iface_propagation_with_stage1_byte_equal` — **overclaims** if read as all stage1 equal |
| Conclusion inference | More careful: says stage1 `.hi`/`.o`/`.a` byte-equal (acceptable wording) |
| QUICK-VERDICT | Omits the 88 stage1 non-hi residual — misleading at a glance |
| Review gate | `review-546`; 43 commits since; not due (due at 50) |
| This review actions | No build, no AUTHORIZED write, no implementation edit, no push, no Rule-14 |

## Verdict

**ACCEPT-WITH-ERRATA** — mismatch harvest is sound and accepted; residual class
hypothesis accepted only with explicit stage1 scope errata.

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

## Errata (blocking for any “all stage1 equal” reading)

1. **Do not claim all stage1 equal.** Only stage1 `.hi` and stage1 `.o`/`.a` are
   shown byte-equal. `nonhi_differ_by_stage.stage1 = 88` remains (bins, cabal
   cache/plan, setup-config, package.cache, logs, etc.).
2. Hypothesis name `…_with_stage1_byte_equal` is **over-scoped**. Prefer
   `stage2_abi_iface_propagation_with_stage1_hi_o_a_byte_equal` (or equivalent)
   and keep the 88 stage1 non-hi as an open frontier for characterization.
3. **Package-db / non-`$out` absolute `-I` UsageFile residual stays open** and is
   **not** assumed causal for this mismatch.
4. Exact `$out/include` materialize (`ccb6551`) did **not** close same-drv
   nondeterminism on NEW drv `rjvmwlzf7c…`.

## Findings

| ID | Sev | Finding |
| --- | --- | --- |
| F1 | P0 | Hypothesis / QUICK-VERDICT can be misread as “all stage1 equal” while 88 stage1 non-hi differ — wording must be corrected before any fix surface is named. |
| F2 | P1 | Dominant residual mass remains stage2 `.hi` (4271) with stage1 `.hi`/`.o`/`.a` equal — consistent with prior C3 class, not a reopen of T1b stage1 Mach-O seed. |
| F3 | P1 | Next step is bounded read-only characterization of the 88 stage1 non-hi **and** stage2 seed/propagation split on preserved outs only. |
| F4 | P2 | Package-db residual remains open; not proven causal here. |
| F5 | P2 | Infra supervisor orphan + reattach documented; single nix-build client; does not invalidate mismatch. |
| F6 | P2 | File-census includes 24 symlinks; regular-file independent census differs by ≤2 md5 rows — not material. |

## Next permitted step

Bounded **read-only** root-frontier characterization on preserved baseline
`6i4sqadh…` and check `s2cc547l…`: stratify the 88 stage1 non-hi and the stage2
seed vs propagation split. **No** implementation, retry, Rule-14, build, fix,
AC6, or push.
