<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.12-r3 Array# / SmallArray# — evidence

- Branch: `agent/grok/w1.12-array-r3`
- Base: `197c2bbc` (rebased; DNI tip `8750b8c1` not amended)
- Authority: `coord/verdicts/W1.12-r2-8750b8c1.md` (AS-1/2/4, AR-7)
- Recorded: 2026-09-23

## Slice accounting (not W1.12 done)

Specs **18 of 32** Array/SmallArray primops (same as r2). Remaining **14**
family rows stay refused. **Do not mark W1.12 done.**

`SPEC_ABI=ghc-jvm-spec-w1.12`
`SPEC_INVENTORY_DIGEST=4f50a852a624135db066c64a1dac300224ff623f65516f53f244945b905c8d6d`
(265 production Spec rows.) No `primops/**` / `generate_primops.py` on this tip
(AR-6 deferred to governor integrate).

## AS-2 — commit order

Corpus commit precedes Spec/lowering (wave plan §4). Order:
corpus → RTS → Spec → wire/mutants.

## AS-4 — cas failure witness + clone/freeze offsets

| Case | Shape | Expected |
|---|---|---|
| ArrayCasIdentity | distinct-box CAS fail prints witness payload; then ok | 1019 |
| ArrayClone | `cloneMutableArray#` offset 1# n 2# on length 4 | 2099 |
| ArrayFreezeVsUnsafe | `freezeArray#` offset 1# n 1# on length 3 | 21 |
| ArrayRW | init fill + distinct indices | 7123 |
| SmallArrayRW | init + non-zero index | 59 |
| ArrayCopyOverlapFwd/Bwd | copyMutable overlap both dirs | 123 / 12344 |

All transcripts tool-written (no `note` / `repaired_at`); `rts=threaded`.

## AS-1 / AT-1 — named mutants RED (replayable)

### Corpus kills (`conformance/mutants/array/` + `make conformance-mutation-check FEATURE=array`)

| Mutant | Defect | Kill channel |
|---|---|---|
| cas-ignore-expected | CAS ignores expected; always stores update | check-jvm DIFFERENT + exit=1 |
| collapse-indices | read/write always slot 0 | check-jvm DIFFERENT + exit=1 |
| copyTo-forward-overlap | element loop instead of memmove | check-jvm DIFFERENT + exit=1 |
| casArr-fail-returns-expected | casArr failure path returns expected | check-jvm DIFFERENT + exit=1 |

Committed CM log: `oracle/0000/evidence/2026-09-23-w1.12-array-r3/at1-conformance-mutation-check.log`.

### MemCheck-only (crash corpus; not CM value kills — labelled AT-1)

Patches under `scripts/array_mutations/`; runner `scripts/array_mutation_check.py`;
target `make array-mutation-check`. Do **not** claim corpus/CM kills for these.

| Mutant | Defect | Needle |
|---|---|---|
| ignore-init | `newFilled` skips init fill → NPE / fault | `FAIL arr-newFilled-init` |
| unsafeFreeze-write-trap | write throws when frozen | `frozen` |

**Replaced** vacuous `cas-value-equality` (`equals`-based CAX is identity on
closures without `equals` override → all-`same` under ArrayCasIdentity).

## AR-7 / AS-6 — loud out-of-int sizes/indices

Array-family emitters use `Math.toIntExact` (no silent `l2i`).
`CompilerAbiCheck`: `newArray# 4294967299#` and index `2^32+1` fault with
`ArithmeticException`; in-range `newArray# 3#` admits.

## AR-8 — conformance-check wire

`Makefile` `conformance-check` runs validate/census/check-native/check-jvm for
`exception,array`.

## Residuals / follow-ups (non-blocking READY)

1. AR-6 primops inventory / `generate_primops.py:774` — governor at integrate.
2. AS-3: ignore-init / collapse-indices already mutate RTS (`HsArray`), not the
   test program (closed on this tip relative to r2 AS-3 note).
3. AS-7 MEMORDER row + multi-thread `casArray#` test.
4. AS-8 SmallArray compiled cases.
5. AR-9 bridge note in TEST.toml.
6. AR-10 comment fix.
7. Remaining 14 Array/SmallArray primops.

## AT-1 CM summary (quoted from target)

```
### conformance-mutation array/cas-ignore-expected -> rc=1 same=12 DIFFERENT=2 RED-ok
### conformance-mutation array/casArr-fail-returns-expected -> rc=1 same=12 DIFFERENT=2 RED-ok
### conformance-mutation array/collapse-indices -> rc=1 same=2 DIFFERENT=12 RED-ok
### conformance-mutation array/copyTo-forward-overlap -> rc=1 same=12 DIFFERENT=2 RED-ok
conformance-mutation-check: 4 mutants RED-ok
```
