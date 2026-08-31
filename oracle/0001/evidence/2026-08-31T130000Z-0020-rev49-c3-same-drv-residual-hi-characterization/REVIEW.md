<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — C3 same-drv residual .hi characterization (130000Z)

**Reviewer:** independent read-only subagent  
**Subject:** `2026-08-31T130000Z-0020-rev49-c3-same-drv-residual-hi-characterization`  
**Reference check package:** `2026-08-31T110000Z-0020-rev49-c3-bootstrap-j1-same-drv-nix-build-check-package`  
**Goal:** 0020 Rev49  

## VERDICT: ACCEPT-WITH-ERRATA

The characterization’s **facts** (stage1 byte equality, census counts, T1b contrast, narrow-sample show-iface probes) reproduce independently against preserved Nix outs. The **dominant residual pattern** is stage2 ABI/iface propagation with equal `src_hash` and no stage1 object seed on this drv. The packaged **single-class hypothesis is over-scoped**: adversarial stratified sampling finds a secondary `byte_diff_only` bucket and an unprobeable `stage2/build/build` bucket that the 100-file sample never touched.

## Permissions

| Permission | Value | Rationale |
|---|---|---|
| `implementation_permitted` | **false** | No causal lever proven; residual not reduced to one fix surface |
| `retry_permitted` | **false** | Characterization incomplete for ~834/5685 `.hi` paths; retry would not isolate |
| `fix_permitted` | **false** | Multi-class / unprobeable strata remain; AC6 false |

## Facts (verified)

- Preserved outs exist: baseline `hm27f8b1…`, check `1zczfqng…`.
- Re-running `run_characterization.py` reproduces: `hi_differ=5685`, `stage1_hi_differ=0`, `stage1_o_or_a_differ=0`, stage buckets `{stage2: 4273, lib: 1412}`.
- Reference check package 110000Z corroborates: `n_md5_differ=6044`, `hi_differ=5685`, `stage1_object_archive_differ=0`.
- T1b contrast constants match T1b package 211000Z (`8613` md5 / `5682` hi / `2013` stage1 `.o`/`.a`).
- 100/100 sampled `cabal-store/stage2/host/.../ghc-9.14/` paths classify as `abi_iface_propagation_src_equal` (reproduced).
- Adversarial 80-file samples (script-identical logic): `stage2/build/host` 80/80 propagation; `lib/ghc-9.14` 80/80 propagation; `lib/other` 80/80 propagation.
- `stage2/build/build` (563 eligible `.hi`): `ghc --show-iface` fails with iface version mismatch (`wanted 9140, got 9084`) — tooling cannot classify.
- `stage2/src/.../.p-det-optp-out-stable` (271 eligible): sample 71/80 `byte_diff_only` (md5 differ; parsed ABI/src/opt/flags equal on both sides).
- Non-`.hi` residual: 357 md5-differ files (`stage2` 229, `stage1` 83, `cabal-store` 31, `lib` 13, `bin` 1); not stratified by this package.

## Inferences (supported)

- C3 closed the T1b stage1 Mach-O/`.o` residual **class on this drv** (stage1 `.hi`/`.o`/`.a` byte-equal vs T1b’s 2013 object/archive diffs).
- Residual `.hi` mass is **predominantly stage2**, not stage1-seeded byte drift.
- Within probeable install-tree prefixes, **`abi_iface_propagation_src_equal` dominates** (~4850+ of 5685 by prefix arithmetic minus unprobeable build/build tree).

## Hypotheses (errata applied)

| Claim in package | Review disposition |
|---|---|
| `single_class_stage2_bootstrap_iface_nondeterminism_without_stage1_object_seed` | **Accepted with errata** — restate as **dominant-class** hypothesis, not exclusive single class |
| Residual “predominantly stage2 iface propagation, not Mach-O cascade” | **Supported** for C3 vs T1b contrast |

## Findings

| ID | Sev | Label | Finding |
|---|---|---|---|
| F1 | P1 | inference | **Single-class hypothesis overreach.** Sample covers 100/5685 (1.8%) from one prefix only; does not establish uniformity across all differing `.hi`. |
| F2 | P1 | fact | **`stage2/build/build` bucket uncharacterized (563 `.hi`).** `show-iface` fails (iface 9084 vs 9140); excluded from sample and census class labels. |
| F3 | P1 | fact | **Secondary residual class present.** `stage2/src/.../.p-det-optp-out-stable` paths (~271) show `byte_diff_only` in adversarial sample (71/80), not ABI propagation. |
| F4 | P2 | fact | **Non-`.hi` residual unaddressed.** 357 md5-differ non-`.hi` files (mostly `stage2/` 229) remain unstratified; blocks “single residual class” for full check output. |
| F5 | P2 | inference | **T1b contrast imported, not recomputed** in-script; values match prior evidence packages (acceptable for read-only package, not a fresh census). |
| F6 | P3 | hypothesis | Sorted-prefix sample is deterministic but not prefix-stratified; later buckets (`build/build`, `src/det`) were invisible to the 100-file draw. |

## Single-class hypothesis

**Accepted with errata.**

- **Accepted:** Dominant probeable class is stage2 ABI/iface propagation with equal `src_hash`, without stage1 object/archive seed, on C3 same-drv check outs.
- **Errata:** Not a proven single class for all 5685 `.hi` or full 6044 md5-differ set; at least two additional strata (`byte_diff_only` det paths; unprobeable `build/build` iface-version mismatch).

## Next permitted step

Bounded read-only isolation of the `stage2/build/build` iface-version bucket and `stage2/src` `byte_diff_only` bucket on preserved outs — **no implementation, no retry, no fix naming** until independently reviewed and a causal lever is proven.
