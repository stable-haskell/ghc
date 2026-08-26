<!-- SPDX-License-Identifier: Apache-2.0 -->
# 033000Z — Rev47 D9 split authorization decision review

Cleared-context **decision** review only. Not an oracle.
Does **not** execute D9 / D9a / D9b. No build. No fix. No commit.

## Question

032500Z said D9 was **not permitted by D8 alone** and listed a disjunction. What is authorized now?

## Options

| ID | Option | This review |
|----|--------|-------------|
| **A / D9a** | Read-only pinned Cabal call-graph: every `Paths_*.hs` rewrite via `rewriteFileLBS` / `writeFileAtomic` / `rewriteFileEx` (and equivalent), with post-iface reachability | **AUTHORIZED** |
| **B / D9b** | New bounded instrumented realization (path/MD5 capture at summarisation) | **NOT authorized** (`false`) |
| Combined “D9” | Undifferentiated 032500Z disjunction | **NOT authorized** |

## Verdict

| Gate | Value |
|------|-------|
| `d9a_permitted` | **true** |
| `d9b_permitted` | **false** |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |
| AC6 | false |
| Execute D9 in this package | **false** |

**Prefer A first:** it is pin-bounded, read-only, and can confirm or falsify post-iface Paths rewrite without consuming standing-auth or Wire20.

**B stays false** until D9a finishes and a **fresh** review (if needed) defines exact instrumentation, test seam, resource limits, and explicit not-retry / not-Wire20 classification.

## Prior

- `2026-08-26T032500Z-0020-rev47-d8-getfilehash-path-adversarial-review`
- D8 diagnostics under `…/170000Z-…/deep-triage/diagnostics-d8/`
