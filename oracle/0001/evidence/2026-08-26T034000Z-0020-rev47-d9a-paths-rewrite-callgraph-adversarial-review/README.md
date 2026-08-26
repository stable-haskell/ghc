<!-- SPDX-License-Identifier: Apache-2.0 -->
# 034000Z — Rev47 D9a Paths rewrite call-graph adversarial review

Cleared-context review of D9a. Not an oracle.
Does **not** execute D9b. No build / fix / commit.

## Verdict

| Gate | Value |
|------|-------|
| D9a accepted | **true** |
| Cabal post-iface rewrite explains check mismatch | **false** (falsified under pin + D4/D8) |
| `d9b_permitted` | **true** (exact contract; not launched here) |
| Optional D10 wrapper census | permitted; does not block D9b |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |
| AC6 | false |

## D9a core

Same-iteration post-iface `Paths_*.hs` rewrite: **UNREACHABLE**.  
Later preBuild rewrite: reachable but **equality-guarded**.  
Persisted check LBI/Paths embed baseline `rrrvffhf…` → Cabal rewrite class does not explain src≠hs.

## D9b contract (authorized, not executed)

- Hook: `summariseModuleWithSource` after `ml_hs_file` + `getFileHash` for **Paths_Cabal** and **Paths_haddock_api** only  
- Record: abs path, MD5/Fingerprint hex, module, buf-branch flag  
- Seam: wrap-only; no stabilize semantic change; failing-first tests first  
- Not a 170000Z retry; not Wire20; launch still separately standing-auth gated  

## Evidence

- D9a: `…/170000Z-…/deep-triage/diagnostics-d9a/`
- Auth parent: `2026-08-26T033000Z-0020-rev47-d9-split-authorization-decision-review`
