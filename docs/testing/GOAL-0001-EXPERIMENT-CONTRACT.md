<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0001 experiment contract (frozen)

This contract is frozen **before** spike implementation. Do not edit
acceptance observations, seeds, thresholds, or decision criteria after
results are visible except by an explicit goal revision.

Machine-readable copy: [`oracle/0001/contract.json`](../../oracle/0001/contract.json).
Case categories: [`GOAL-0001-FALSIFICATION-MATRIX.md`](./GOAL-0001-FALSIFICATION-MATRIX.md).

## Pins (unchanged from Goal 0000)

| Surface | Value |
|---|---|
| Source profile | `stable-ghc-9.14` |
| GHC origin | `https://github.com/stable-haskell/ghc` |
| GHC rev | `2c2ebfa8a18a017f023d3681efc98e6731281abd` |
| JDK | `jdk-25` (Temurin), classfile 69 |
| Machine model | `jvm64` |
| Bytecode library | JDK 25 Class-File API |
| Native oracle flags | `-O0` |

`sources/manifest.json` and `profiles/initial-profile.json` are not edited
by Goal 0001.

## Seeds

| Name | Value |
|---|---:|
| reachability random graphs | 20260820 |
| classfile adversarial | 20260821 |
| storage microbench | 20260822 |

## Thresholds

| Name | Value |
|---|---:|
| HRP max fixed-point rounds | 1024 |
| HRP max chain length | 64 |
| HRP max objects | 10000 |
| random graphs | 32 |
| direct-call fuel | 64 |
| Java accelerator max frames | 256 |
| Haskell logical stack limit | 10000 |
| method code max | 65535 |
| constant pool max | 65535 |
| split block max bytes | 8000 |
| storage iterations | 100000 |
| storage wall seconds | 120 |

## Decision rule

One verdict per joint (`reachability`, `deadlock`, `stack`, `ffi`,
`classfile`, `storage`):

- `PASS`
- `PASS-WITH-BOUND` — represented with an explicit bounded target-defined limitation
- `FAIL-IMPLEMENTATION` — prototype defect; one justified repeat
- `FAIL-ARCHITECTURE` — baseline cannot satisfy required semantics
- `UNRESOLVED` — evidence insufficient; dependents stay blocked

A performance result cannot turn a semantic failure into `PASS-WITH-BOUND`.

## Oracle inputs

Haskell sources under `oracle/0001/src/` are coordinator-owned inputs.
Normalized native outputs live in `oracle/expected/0001/` after a trusted
capture with the pinned compiler. Implementation slices may not edit those
expected files.

Named programs at freeze:

- `WeakKeyLive.hs` — HRP-001
- `WeakKeyDeadCycle.hs` — HRP-002; native probe is `deRefWeak` inactivity after major GC, not finalizer completion
- `WeakChain.hs` — HRP-003
- `NodupOnce.hs` — STACK-006; native probe is exception after the effect then retry
- `DeepRec.hs` — STACK-001 (native contrast only; depth 200 is not the overflow falsifier)

Cases with `oracle_program: null` are spike/reference-model cases. Native
GHC programs may be added later in a dedicated oracle commit without changing
required observations.

## Forbidden in spikes

- `sun.misc.Unsafe` and successors
- JNI / private JVM APIs
- `Thread.stop` / `suspend` / `resume`
- Java interruption as Haskell async delivery
- Java stack inspection as the semantic stack
- `<clinit>` CAF evaluation
- packed guest heap unless this goal falsifies hybrid reachability and a new ADR records measured alternatives
