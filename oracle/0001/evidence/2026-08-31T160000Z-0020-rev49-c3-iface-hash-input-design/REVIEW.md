<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — C3 iface-hash-input design (160000Z)

**Reviewer:** independent read-only subagent  
**Subject:** `2026-08-31T160000Z-0020-rev49-c3-iface-hash-input-design`  
**Prior review:** `2026-08-31T150000Z-0020-rev49-c3-causal-attribution-byte-diff-nonhi/REVIEW.md` (ACCEPT-WITH-ERRATA; F1–F4 closed; `design_proposal_permitted=true`)  
**Goal:** 0020 Rev49  

## VERDICT: ACCEPT-WITH-ERRATA

Bounded read-only design correctly keeps lever/impl/retry/fix/build/AC6 closed and cites the pinned `iface_hash` formula. DESIGN.md mostly respects INV-TEST labeling and does **not** treat printed show-iface equality as structural equality of fingerprint inputs. Errata required on (1) `conclusion.json` overclaim that the delta is “outside currently printed fingerprint inputs,” (2) census provenance (`50/50` aggregates with only 12 embedded samples), and (3) UsageFile/`mi_deps` conflation in candidate ranking and `dep_*` field names.

## Permissions

| Permission | Value | Rationale |
|---|---|---|
| `implementation_permitted` | **false** | No lever; design only |
| `retry_permitted` | **false** | No Rule-14 surface |
| `fix_permitted` | **false** | No named causal input |
| `build_permitted` | **false** | Explicitly closed |
| `causal_lever_proven` | **false** | Correct |
| `ac6` | **false** | Correct |
| `push` | **false** | Correct |
| Rule-14 | **not authorized** | Standing auth does not apply |

## Formula verification

**FACT — verified.** Pinned
`2026-08-21T085000Z-0020-hi-semantic-diff/sources-ghc/GHC.Iface.Recomp.iface_hash.hs`
matches live `.cache/ghc-native/src/compiler/GHC/Iface/Recomp.hs` L1213–1224 (rev `2c2ebfa8…`, same as gate logs):

`computeFingerprint putNameLiterally (mi_abi_mod_hash abiHashes, mi_self_recomp_info iface0, mi_deps iface0)`.

`completePartialModIface` writes `mi_iface_hash_`; show-iface prints it as `interface hash:`.

## Printed census cannot prove `mi_self_recomp_info` / `mi_deps` equality

**Explicit:** The printed-deps census establishes equality of **show-iface projections only** — import-usage fingerprint sets, `addDependentFile` path/hash lines, and other printed fields. It **cannot** establish equality of fingerprint-tuple components `mi_self_recomp_info` or `mi_deps`.

Concrete gaps (live GHC):

- `UsageFile`/`addDependentFile` are `mi_sr_usages` under **`mi_self_recomp_info`**, not `mi_deps`.
- `pprUsage UsageFile` omits Binary field `usg_file_label`.
- `pprDeps` omits `dep_sig_mods_` from `Dependencies`.
- Self-recomp flag payloads print as fingerprint-only without `-fwrite-if-self-recomp-flags`.

## Key claims

| # | Claim | Disposition |
|---|---|---|
| 1 | Fingerprint formula = (mi_abi_mod_hash, mi_self_recomp_info, mi_deps) | **FACT** — pin ≡ live Recomp.hs |
| 2 | Deep sample: printed text equal except interface hash; ABI/src/opt and import fp sets equal | **FACT** — 150000Z 50/50; 160000Z re-asserts |
| 3 | addDependentFile path/content equal under store-norm; check show cites baseline `$out`, not check `$out` | **FACT** (requires full 50-row embed after errata) |
| 4 | “Interface-hash delta is therefore outside currently printed fingerprint inputs” | **FALSE** — overclaim in conclusion.json (pre-errata) |
| 5 | Printed dep equality ⇒ mi_deps / mi_self_recomp_info equal | **FALSE** — must not be inferred |
| 6 | 114900Z UsageFile/$out edge does not explain this host-shadow set | **INFERENCE** |
| 7 | E1–E5 / ranked candidates | **HYPOTHESIS** — design only; no lever |
| 8 | Permissions / causal_lever_proven / ac6 | **FACT** — all correctly closed |

## Findings

| ID | Sev | Label | Finding |
|---|---|---|---|
| F1 | P1 | fact | **conclusion.json observation overclaim.** “Outside currently printed fingerprint inputs” conflates printed projections with tuple components. |
| F2 | P1 | fact | **Census provenance: claims 50, embeds 12.** Aggregates `*_n: 50` with `len(samples)==12`; no producer script. |
| F3 | P1 | fact | **UsageFile mis-bucketed under `mi_deps`.** Candidate #1 and `dep_*` census fields treat addDependentFile/import lines as deps; they are self-recomp usages. |
| F4 | P2 | fact | **Unprinted Binary fields not named** (`usg_file_label`, `dep_sig_mods_`) as why printed equality is insufficient. |
| F5 | P2 | inference | **Candidate #3 largely moot for residual.** `mi_mod_hash = mi_abi_mod_hash`; printed ABI already equal. |
| F6 | P3 | inference | **Smallest falsifier.** Prefer E4 structural decode or E2 recompute as first input-class falsifier; E1 is binary scoping. |

## Counts

- P0: 0  
- P1: 3  
- P2: 2  
- P3: 1  

## Errata required before acceptance

1. Rewrite conclusion observation to match DESIGN.md §2 (unexplained by printed fields; may still be unprinted self-recomp/deps structure).  
2. Fix census: full 50 sample rows; add producer script; add explicit non-claim that printed equality ≠ `mi_self_recomp_info`/`mi_deps` equality.  
3. Split candidates/naming: usages/UsageFile → self-recomp; `mi_deps`/`dep_sig_mods` separate; demote candidate #3; prefer E4/E2 as smallest next.

## Errata resolution (F1–F6)

| ID | Resolution |
|---|---|
| F1 | `conclusion.json` rewritten: unexplained by printed projections; may still be unprinted `mi_self_recomp_info`/`mi_deps` |
| F2 | `run_printed_deps_census.py` embeds all 50 sample rows |
| F3 | UsageFile/usages → self-recomp; `mi_deps` separate; census fields renamed `usage_file_*` |
| F4 | `usg_file_label` / `dep_sig_mods_` named in census + DESIGN gaps |
| F5 | ABI accessor candidate demoted to sanity check |
| F6 | Preferred order **E4 then E2** |

## Next permitted step (after this errata commit)

One bounded **read-only** probe package: **E4** and/or **E2** (small N), optionally **E1** for binary scoping. No implementation, recipe edit, Rule-14, fix naming, AC6, build, or push.
