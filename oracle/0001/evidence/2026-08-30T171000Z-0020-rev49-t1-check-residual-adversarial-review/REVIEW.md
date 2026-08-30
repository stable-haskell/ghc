# T1 same-drv check residual — independent review (171000Z)

**VERDICT: ACCEPT-WITH-ERRATA**

**Scope:** evidence-only; no T1/L1/Option A edits; no heavy build; no push.
**Gate:** 53 commits since `review-496` — feature implement of T1b remains blocked until the review window is cleared by coordinator.

## Summary

- T1 tool Paths (alex/happy/hsc2hs/happy_lib) closed across outs.
- L1 stage1 `.hi` / NoRegs closed (UsageFile identity via byte-equal `.hi`; no separate UsageFile harvest JSON — errata P3).
- Smallest proven sticky roots: `Paths_haddock_api`, `Paths_hpc_bin` (same class as pre-T1).
- Sampled stage2 ghc `.hi` = ABI/iface propagation (src equal); not proven for all 5690 `.hi`.
- Candidate **T1b** = allowlist extend those two basenames only — smallest safe next implement *after* review-496 clearance + implement re-review.
- T1b does **not** claim AC6 / `--check` PASS.

## Findings

| Sev | Finding |
|-----|---------|
| P2 | `show-iface-characterization.json` under-parses; cite residual-root / raw show-iface / unit tests |
| P2 | Propagation claim is sampled (first 100), not exhaustive |
| P3 | Census 8625 vs compare_outs 8629 count drift |
| P3 | No in-package L1 UsageFile harvest JSON |
| P3 | Harvest `unittest.stdout` predates `@expectedFailure` decorator |

## Forbidden until post-implement re-review

- Option A `eeee` for tools/haddock/hpc
- L1 / UsageFile changes
- Allowlist beyond the two basenames / `Paths_*` wildcard / Cabal Paths
- AC6 claim; push; weaken tests; heavy `--check` as success gate before unit gates + re-review

Full agent report retained in session; this file is the durable verdict record.
