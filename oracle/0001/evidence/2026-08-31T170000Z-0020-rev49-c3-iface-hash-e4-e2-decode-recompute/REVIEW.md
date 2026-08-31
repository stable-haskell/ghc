<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — E4/E2 decode/recompute (170000Z)

**Reviewer:** independent read-only subagent  
**Subject:** `2026-08-31T170000Z-0020-rev49-c3-iface-hash-e4-e2-decode-recompute`  
**Prior review:** `2026-08-31T160000Z-0020-rev49-c3-iface-hash-input-design/REVIEW.md` (ACCEPT-WITH-ERRATA; F1–F6 closed; formula verified; next = bounded E4/E2)  
**Pin:** `2026-08-21T085000Z-0020-hi-semantic-diff/sources-ghc/GHC.Iface.Recomp.iface_hash.hs`  
**Goal:** 0020 Rev49  

## VERDICT: ACCEPT

Read-only GHC API probe correctly falsifies “decoded fingerprint-tuple arms differ” for the host-shadow deep sample. Residual is check-out **stored** `mi_iface_hash` inconsistent with a decoded triple that recomputes to the baseline hash. No causal lever is proven. Permissions remain closed. Rule-14 not authorized.

## Permissions

| Permission | Value | Rationale |
|---|---|---|
| `implementation_permitted` | **false** | No lever |
| `retry_permitted` | **false** | No Rule-14 surface |
| `fix_permitted` | **false** | No named fix input |
| `build_permitted` | **false** | Explicitly closed |
| `causal_lever_proven` | **false** | Correct |
| `ac6` | **false** | Correct |
| `push` | **false** | Correct |
| Rule-14 | **not authorized** | Standing auth does not apply |

## Formula verification

**FACT — reconfirmed.** Pin matches live `Recomp.hs` L1213–1224. Probe uses `mi_mod_hash` ≡ `mi_abi_mod_hash`.

## Key claims

| # | Claim | Disposition |
|---|---|---|
| 1 | baseline stored == recompute 50/50 | **FACT** |
| 2 | check stored ≠ recompute 50/50; recompute(check) == stored(baseline) 50/50 | **FACT** |
| 3 | All three arms equal 50/50 | **FACT** |
| 4 | UsageFile path/hash/label equal 50/50 | **FACT** |
| 5 | residual_class naming | **OK** — not a lever |
| 6 | causal_lever_proven=false; all fix gates false | **FACT** |

## Findings

| ID | Sev | Finding |
|---|---|---|
| F1 | P3 | `samples` is 10-row preview; full embed under `all_rows` (noted in summary) |
| F2 | P3 | Package hashes/producer note; probe binary not retained |

## Next permitted step

Coordinator-scoped read-only probe of check-out `mi_iface_hash` write-site vs equal decoded triple. No implementation, Rule-14, AC6, build, or push.
