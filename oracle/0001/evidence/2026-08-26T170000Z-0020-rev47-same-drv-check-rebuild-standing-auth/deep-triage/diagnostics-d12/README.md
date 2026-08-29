<!-- SPDX-License-Identifier: Apache-2.0 -->
# D12 — Stage1 flag-hash DynFlags field (cpp path strings)

Goal 0020 AC6. Read-only. No heavy Nix build. No recipe fix.

## Question

Which unprinted stage1 `fingerprintDynFlags` input causes flag-hash-only drift
on `ComponentsGraph.hi` (D11)?

## Answer (FACT + labeled open)

**Causal field class:** `fingerprintDynFlags` **`cpp`** triple path strings:

1. `flattenIncludes includePathsMinusImplicit` — `-I` and `setStubDir` leakage from `-outputdir`/`-stubdir`
2. `opt_P_signature` — `-optP` path (e.g. `cabal_macros.h`)

Bootstrap GHC 9.8.4 is **untouched** by `optp_out_stable` (cabal-e1). Local GHC 9.8.4
isolation probes prove each of `-I`, `-optP`, and stubdir/outputdir alone flips
`flag hash` with ABI stable.

Production which-member for the exact `3cf19e75…`/`9931b7ba…` pair is **not**
uniquely proven (LBI identical; live argv absent).

## Gates

`fix_permitted` / retry / wire20 / heavy-build / AC6: **false**.

## Artifacts

- `d12-summary.json`, `lbi-render/`, `local-probe/isolation-results.json`, `excerpts/`
