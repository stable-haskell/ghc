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

## AS-1 — named mutants RED (replayable)

Patches under `scripts/array_mutations/`; runner
`scripts/array_mutation_check.py`; target `make array-mutation-check`.
Each log ends with a real `exit=<rc>` (non-zero). MemCheck needles prove RED.

| Mutant | Defect | Needle |
|---|---|---|
| ignore-init | `newFilled` skips init fill | `FAIL arr-newFilled-init` |
| collapse-indices | read/write always slot 0 | `FAIL arr-index-distinct` |
| copyTo-forward-overlap | element loop instead of memmove | `FAIL arr-copyTo-overlap-fwd` |
| unsafeFreeze-write-trap | write throws when frozen | `frozen` |
| cas-ignore-expected | CAS ignores expected; always stores update | `FAIL arr-cas-identity-fail` |

**Replaced** vacuous `cas-value-equality` (`equals`-based CAX is identity on
closures without `equals` override → all-`same` under ArrayCasIdentity). The
replacement is catchable by MemCheck and by the corpus fingerprint.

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
