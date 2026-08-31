<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — C3 secondary residual isolation (140000Z)

**Reviewer:** independent read-only subagent  
**Subject:** `2026-08-31T140000Z-0020-rev49-c3-secondary-residual-isolation`  
**Prior review:** `2026-08-31T130000Z-0020-rev49-c3-same-drv-residual-hi-characterization` (ACCEPT-WITH-ERRATA)  
**Goal:** 0020 Rev49  

## VERDICT: ACCEPT-WITH-ERRATA

The package closes the three 130000Z errata buckets on preserved outs with independent full-census reproduction. **Facts:** census counts, reader correction for iface 9084, and coarse non-`.hi` stratification. **Inferences:** byte-diff mechanism labels and “residual_classes_proven” root-cause wording exceed what the probes establish. **Causal lever proven:** **no** (correctly recorded).

## Permissions

| Permission | Value | Rationale |
|---|---|---|
| `implementation_permitted` | **false** | Isolation only; no causal lever or fix surface |
| `retry_permitted` | **false** | Same-drv outs fully characterized for requested buckets; retry would not isolate further without new attribution design |
| `fix_permitted` | **false** | Multi-class residual remains; AC6 false |
| `design_proposal_permitted` | **true** | Bounded read-only causal-attribution design for byte-diff mechanism and non-`.hi` coarse buckets may be drafted; no fix naming or implementation |

## Facts (verified)

- Preserved outs exist and match script paths: baseline `hm27f8b1…`, check `1zczfqng…` (26490 files each).
- Independent md5 census reproduces: `stage2/build/build` `.hi` differ **563**; `stage2/src/.../.p-det-optp-out-stable` `.hi` differ **271**; non-`.hi` differ **357** (mechanism sum 357).
- Full-census `ghc --show-iface` with pinned **GHC 9.8.4** (iface **9084**) on all 563 `stage2/build/build` `.hi`: **563/563** `abi_iface_propagation_src_equal` (matches `build-build-hi-isolation.json`).
- Full-census per-rel reader on all 271 det-src `.hi` (build/build shadow → 9.8.4, else → 9.14): **71** `abi_iface_propagation_src_equal`, **200** `semantic_hashes_equal_byte_diff` (matches `det-src-byte-diff-isolation.json`).
- **24/24** det-src build/build shadow paths: GHC 9.14 `--show-iface` parses equal pairs where 9.8.4 shows ABI propagation — confirms 130000Z “unprobeable” was **wrong-reader/tooling**, not absent signal.
- GHC 9.14 on sample `stage2/build/build` `.hi`: parse empty/failed (10/10 sample); supports reader-fix narrative.
- `non-hi-residual-isolation.json` stratification sums to 357; representative samples show ABI field drift in `.conf` files and Mach-O UUID/code-signature deltas in `bin/ghc`.
- `prior-conclusion-correction.json` correctly amends 130000Z exclusive single-class hypothesis to **dominant-class only**.
- `conclusion.json` records `causal_lever_proven: false`, `ac6: false`, implementation/retry/fix false.

## Inferences (supported)

- 130000Z **F2 resolved:** `stage2/build/build` bucket is same dominant ABI/iface propagation class as other probeable stage2 prefixes, once iface 9084 reader is used.
- 130000Z **F3 refined:** det-src `.hi` residual splits into (a) **71** propagation shadows (including 24 build/build shadows) and (b) **200** semantic-hash-equal byte diffs on host shadows.
- 130000Z **F4 partially closed:** 357 non-`.hi` files receive prefix/suffix/mechanism labels; dominant buckets are cabal metadata (174), other binary/text (111), package.conf ABI drift (32).
- **138/200** semantic-hash-equal byte-diff files differ in file size (independent census); supports non-payload-only drift but does not identify write site.

## Hypotheses (not proven)

| Claim | Disposition |
|---|---|
| `residual_classes_proven` in `conclusion.json` | **Over-strong** — census isolation proven; mechanisms/root causes are not |
| `early_header_or_length_field_candidate` for 200 byte diffs | **Sample hypothesis only** (40 probes; heuristic tag) |
| `det_src_shadow_host_semantic_equal_byte_diff` as a named fix surface | **Premature** — class label OK; causal lever absent |
| `non_hi_cabal_metadata_and_cache_plan_drift` as unified class | **Coarse stratification** — 111 files remain `other_binary_or_text` |

## Findings

| ID | Sev | Label | Finding |
|---|---|---|---|
| F1 | P1 | inference | **`residual_classes_proven` overclaims.** Census classes for three buckets are verified; mechanism/root-cause language in conclusion exceeds evidence. |
| F2 | P1 | inference | **Byte-diff mechanism is sample-only.** Tags (`early_header_or_length_field_candidate`, `size_mismatch`) come from 40/200 probes with heuristic rules, not full-census mechanism proof. |
| F3 | P2 | fact | **Some semantic-hash-equal byte diffs have unequal normalized show-iface text** while parsed hashes match — text/normalization is not a sufficient secondary oracle for this class. |
| F4 | P2 | fact | **`prior-conclusion-correction.json` addendum not emitted by `run_isolation.py`.** On-disk JSON includes `140000Z_isolation_addendum`; script `prior_conclusion_correction()` omits it — re-run would drop addendum. |
| F5 | P2 | fact | **Non-`.hi` bucket `other_binary_or_text` (111 files) remains coarse** — stratification satisfies 130000Z F4 scope but not uniform mechanism attribution. |
| F6 | P3 | hypothesis | **`run_isolation.stdout` truncates conclusion** vs full `conclusion.json` — minor evidence completeness gap. |

## Causal lever

**Not proven.** Isolation establishes *what* differs and *how it classifies under show-iface/hash probes* on preserved outs. It does not establish compiler/RTS write-site, ordering lever, or falsifying experiment for any fix.

## Relation to 130000Z errata

| 130000Z finding | 140000Z disposition |
|---|---|
| F2 build/build unprobeable (9084 vs 9140) | **Closed** — 563/563 propagation with GHC 9.8.4 |
| F3 det-src byte_diff_only secondary class | **Refined** — 200 semantic-hash-equal byte diff + 71 propagation |
| F4 non-`.hi` unstratified | **Partially closed** — 357 labeled by mechanism heuristics |
| F1 single-class overreach | **Amended** via `prior-conclusion-correction.json` |

## Next permitted step

Draft bounded read-only causal-attribution design for the 200 host-shadow semantic-hash-equal byte-diff class (full-census size/offset census, stronger mechanism rules) and for coarse non-`.hi` buckets — **no implementation, retry, fix naming, or AC6 claim** until reviewed.
