<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — C3 causal attribution byte-diff / non-hi (150000Z)

**Reviewer:** independent read-only subagent  
**Subject:** `2026-08-31T150000Z-0020-rev49-c3-causal-attribution-byte-diff-nonhi`  
**Prior review:** `2026-08-31T140000Z-0020-rev49-c3-secondary-residual-isolation/REVIEW.md` (ACCEPT-WITH-ERRATA)  
**Goal:** 0020 Rev49  

## VERDICT: ACCEPT-WITH-ERRATA

Core attribution claims on preserved outs `hm27f8b1…` vs `1zczfqng…` verify. The 140000Z `semantic_hashes_equal_byte_diff` label for 200 det-src host-shadow `.hi` was a parser false positive (`HASH_RE` lacked 9140 `interface hash` → vacuous iface equality). Corrected class is `iface_hash_differs_abi_src_opt_equal` for all 200. Deep sample and byte-offset census support interface-hash-only printed drift with equal import-usage fingerprint sets. Non-`.hi` coarse bucket refined; store-path norm closes 0. **Causal lever proven: no** (correctly recorded). Errata: script/stdout vs enriched JSON provenance drift, and 111→118 framing.

## Permissions

| Permission | Value | Rationale |
|---|---|---|
| `implementation_permitted` | **false** | No causal lever; attribution only |
| `retry_permitted` | **false** | No Rule-14 / supervised retry surface |
| `fix_permitted` | **false** | Residual multi-bucket; AC6 false |
| `design_proposal_permitted` | **true** | Bounded read-only design for *why* interface hash differs (inputs/write-site characterization) may be drafted; no fix naming |

## Key claims (verified)

| # | Claim | Disposition |
|---|---|---|
| 1 | 140000Z labeled 200 `semantic_hashes_equal_byte_diff` because `HASH_RE` missed 9140 `interface hash`; corrected class `iface_hash_differs_abi_src_opt_equal` for all 200 | **FACT** — prior `run_isolation.py` `HASH_RE` has `iface hash` only; classifier uses `interface_hash` → `None==None`; 150000Z full det-src census 71+200 |
| 2 | Deep sample 50/50: only printed field differing is interface hash; import-usage fingerprint sets equal; ABI/src/opt equal | **FACT** (sample) — all 50 probes `line_diff_kinds={hash_line:2}`, `import_hash_set_equal=true`, class `iface_hash_differs_abi_src_opt_equal`; live `show-iface` on 5/5 probes confirms only `interface hash` among named hashes |
| 3 | Byte first-diff offsets 13 (138) and 31 (62); BE32 deltas often multiples of 65536 | **FACT** — full 200 census histogram; top BE32 patterns dominated by off12 ±65536/±131072 (138 of top-20 counts); live Base.hi first_diff=13, ΔBE32@12=+65536; Class.hi first_diff=31 |
| 4 | Non-hi other ~118: mostly cabal cache/build (73), package.cache, plans, executables; store-path norm closes 0 | **FACT** — independent md5 census reproduces other=118; tags 73/7/14/19/5; `equal_after_store_norm_n=0` for 117 with store embeds |
| 5 | `causal_lever_proven` remains false | **FACT** — correctly false; no write-site / falsifying lever |

## Facts (additional)

- Preserved outs present; GHC from baseline out used for live probes.
- 140000Z F3 (“semantic-hash-equal but norm show-iface text differs”) is explained: text differed on unparsed `interface hash`.
- `hi_dominant_first_diff_offset` and corrected class counts consistent across `hi-byte-diff-attribution.json` and `conclusion.json`.
- Store paths in 199/200 studied `.hi`; norm closes 0/199 — residual not solely `$out` spelling.

## Inferences (supported, not levers)

- Offset-13 BE32 multiples of 65536 are consistent with a high-halfword / length-adjacent field near the 9140 version header; offset-31 cluster often hits fingerprint bytes. Neither identifies a compiler write-site.
- Non-hi residual is cabal cache/plan/exec content beyond store-path spelling.

## Hypotheses (not proven)

| Claim | Disposition |
|---|---|
| Interface-hash drift is the *causal* root of det-src host-shadow `.hi` byte diffs | **Characterization only** — printed field and class corrected; inputs to iface hash unknown |
| BE32 Δ±65536 is a length/version field encoding | **Heuristic** from offset census |
| Cabal cache/plan/exec drift shares one mechanism with `.hi` iface hash | **Unproven** — separate residual classes |

## Findings

| ID | Sev | Label | Finding |
|---|---|---|---|
| F1 | P2 | fact | **`run_attribution.stdout` / committed `run_attribution.py` under-emit vs on-disk JSON.** Stdout conclusion has 1 `hi_inference`; `conclusion.json` has 4 plus `non_hi_inferences`/`observation`. Script inference gates would not emit the deep-sample-only-iface sentence when `deep_sample_import_hash_diff_n==0`. Re-run from script alone would drop enriched claims. |
| F2 | P2 | fact | **111→118 is classifier merge, not “basename edge cases.”** 140000Z: `other_binary_or_text` 111 + `text_or_binary_with_store_embed` 7 = 118. 150000Z `classify_non_hi_coarse` drops the store-embed intermediate label, folding into other. README/conclusion framing underspecifies this. |
| F3 | P2 | fact | **Deep-sample probe rows omit src/opt/orphan/hpc/plugin fields** — equality asserted via class + excerpts; independent audit requires re-running `show-iface` (done here for 5 probes). |
| F4 | P3 | inference | **`conclusion.json` omits `design_proposal_permitted`** — permissions otherwise correctly all-false for impl/retry/fix. |
| F5 | P3 | hypothesis | **Offset-13 “high-halfword” story is inference** — correctly not elevated to lever; keep separate from facts. |

## Causal lever

**Not proven.** Package corrects misclassification and attributes residuals (iface-hash-only among printed fields; cabal/cache/exec non-hi). It does not establish iface-hash inputs, write-site, ordering lever, or a falsifying experiment authorizing fix/retry/implementation.

## Relation to 140000Z errata

| 140000Z finding | 150000Z disposition |
|---|---|
| F1 `residual_classes_proven` overclaim | N/A this package (no such claim); lever correctly false |
| F2 byte-diff mechanism sample-only | **Superseded** — full 200 offset census + 50 deep text probes; class corrected |
| F3 norm text ≠ while “hashes equal” | **Explained** — missed `interface hash` parser |
| F5 coarse other 111 | **Refined** to 118 with basename/tag breakdown (errata F2 on 111→118 framing) |

## Counts

- P0: 0  
- P1: 0  
- P2: 3  
- P3: 2  

## Errata resolution (F1–F4)

| ID | Resolution |
|---|---|
| F1 | `run_attribution.py` deterministically emits every enriched claim into `hi-byte-diff-attribution.json`, `non-hi-other-attribution.json`, and `conclusion.json`; stdout is the exact conclusion dump. Rerun recorded in `run_attribution.stdout`. |
| F2 | Explicit accounting: **118 = 111 `other_binary_or_text` + 7 `text_or_binary_with_store_embed`** (folded coarse classifier), not basename edge cases — see `folded_other_accounting` / README. |
| F3 | Deep-sample probe rows include `baseline_hashes` / `check_hashes` for interface/ABI/src/opt/flags/orphan/hpc/plugin/export_avails plus per-field equality flags. |
| F4 | `conclusion.json` records `design_proposal_permitted=true`. |
| F5 | Offset-13 BE32 high-halfword wording remains **inference only** (script labels it `INFERENCE only`). |

## Next permitted step

Draft bounded read-only design to characterize **interface-hash inputs / determinism** for the 200 host-shadow `.hi` (still no implementation, retry, fix naming, or AC6) and optionally deepen non-hi cabal-cache content diffs beyond store norm — subject to fresh review.
