<!-- SPDX-License-Identifier: Apache-2.0 -->
# D5 — Paths_* usage/import hashes vs dependency `.hi`

Goal 0020 active. Read-only. No oracle build. No fix/retry/wire20/commit.

Parent: `2026-08-26T024500Z-0020-rev47-d4-paths-log-lbi-adversarial-review` (D5 permitted).

## Determination

| Question | Answer (labeled) |
|----------|------------------|
| Paths src/ABI drift inherited via **usages/import hashes**? | **No** (FACT: usage lists byte-identical) |
| Do any import-closure deps have header drift? | **Yes** — `GHC.Internal.Base`, `GHC.Internal.Types` (**interface hash** only) |
| Does that dep drift appear in Paths usage tokens? | **No** (usage hashes still match stable **ABI hash** fields) |
| Paths drift kind | ABI + interface + src hashes differ; flags/opt/hpc/plugin/export-avails/orphan* equal |
| Consistent with local / non-usage session state for Paths? | **Yes** (INFERENCE) — plus parallel iface-only drift at Base/Types |

**Do not assume field meanings.** Observed: usage import hash **equals** the preferred dependency’s `ABI hash` label on both sides; it does **not** equal that dependency’s `interface hash` when the two differ.

## Exact Paths_Cabal header diffs

| Field | baseline | check |
|-------|----------|-------|
| ABI hash | `5a1e8a6177468c1410fe1db4fed68f3d` | `fcd16916bea598cdcc1a64bacb3bfd8c` |
| interface hash | `dfd8bd09841877cc2f262bad49442060` | `416c3bf2f6980e728e2f9fb512a9aaa0` |
| src hash | `eafa2c921a78178169d018b0f386ab51` | `569b96ae469fabf37c7da88f942da80b` |

Usages (identical both sides), excerpt:

```
usages: [import  -/  Control.Exception 6ff1f858122111983499d40a4b26838f,
         import  -/  Data.Version 48d3ff1c9505a1f3947eabcc09ffcec5,
         import  -/  Prelude a6a4bc16907072e3734a0dac8c24457c,
         import  -/  System.Environment 79c5343cf309f8430f6b9ac6e76d5bf8,
         import  -/  GHC.Internal.Base cffdb3985cf81cecae3531df4d88bff4,
         import  -/  GHC.Internal.Classes 150206c2ed0823fa39c4deaafcf92efa,
         import  -/  GHC.Internal.Data.Version 095ffd3c8799449fd4ac2870504f3365,
         import  -/  GHC.Internal.IO 190677b40dea2a5a6da34d2ccbf60f8c,
         import  -/  GHC.Internal.IO.Exception bdddbf3a3bddfcfdf6cd351a98de4f3a,
         import  -/  GHC.Internal.System.Environment f928417fa7f65a577f72a3d2735d4402,
         import  -/  GHC.Internal.Types 7d23df6381a0a43ffe5f6133a5611290,
         addDependentFile "…/Cabal-3.17.0.1/build/autogen/cabal_macros.h" c5cc4bd7ff544cde2e9a8c7a19af7b33]
```

## Exact Paths_haddock_api header diffs

| Field | baseline | check |
|-------|----------|-------|
| ABI hash | `d36f9fce29f46e0e198996b94d7364a9` | `81499ae763a1fa16bf6e7d4c841094a1` |
| interface hash | `5aef26e1a7cd911b5576629a7aae0511` | `f28c81f315c80deb6fae5957083af8cd` |
| src hash | `f86ae5413fd67d6a5b707e07108c6b52` | `080a2e0c8d4dfa6316284c6f95158491` |

Same 11 import hashes as Paths_Cabal (identical list); `addDependentFile` hash `6b483b977b3ca709d3fd1238ac98669b`.

## Transitive first-divergence (import closure)

At depth 0 among Paths imports:

| Module | ABI | src | interface hash |
|--------|-----|-----|----------------|
| `GHC.Internal.Base` | equal `cffdb398…` | equal `b5da083d…` | `a4e9bba7…` → `abd2cd94…` |
| `GHC.Internal.Types` | equal `7d23df63…` | equal `cc1ed32c…` | `dcf2a851…` → `fb130591…` |

Depth-1: neither Base nor Types has import-header drift further down (their usage lists are equal; preferred import `.hi` headers match).

Other preferred imports (`Prelude`, `Control.Exception`, …): raw `.hi` equal / header fields equal.

## Gates

`fix_permitted` / `retry` / `wire20` / AC6 remain **false** pending review.

## Artifacts

- `d5-summary.json`, `Paths_Cabal-d5.json`, `Paths_haddock_api-d5.json`
- `show-iface/{Paths_*}.{orig,check}.{raw,norm}.txt`
- `dep-first-divergence-excerpts.json`
