<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC4 — the estimator's upper-bound property, audited exhaustively

AC4 rests entirely on `estimate_block` and `estimate_pool` never
under-approximating what the emitter produces. Two fixtures asserted that.
`COST_COPY_SLOT` had already been caught under-shooting once, so two
fixtures standing in for a universal property was not a safe place to leave
the criterion.

The op forms were enumerated **from `lowering/ir.py`**, not from the test
file — a list copied from the tests inherits the blind spot being hunted.

## Two real holes in the pool estimate

`estimate_pool` counted unique `OpLit` texts and nothing else. It missed two
encodings the emitter genuinely produces:

1. **CASE tags.** A non-`__DEFAULT` tag is emitted as `ldc2_w` of a
   `CONSTANT_Long`, which occupies **two** pool entries (JVMS §4.4.5). At 22
   tags the margin was +1; at 23 the estimate was 72 against an actual 73;
   at 80 tags it was −115.
2. **Slot indices past `sipush`.** `loadInt` uses `iconst`/`bipush`/`sipush`
   inside a signed short, and `ldc CONSTANT_Integer` outside it (JVMS
   §4.4.4). A 50-arg jump over slots at 32768+ estimated 72 against an actual
   139; a 300-arg jump, −567. Join params are `loadInt` sources too.

Either hole lets the planner pack a shard that overflows the constant pool
at emit time — precisely what AC4 forbids.

## Controls observed failing

Reverting `estimate_pool` to its pre-fix version while keeping the new tests
reproduces both, in the main checkout:

```
AssertionError: 72 not greater than or equal to 73  : pool estimate 72 < actual 73 (n_tags=23)
AssertionError: 72 not greater than or equal to 139 : pool estimate 72 < actual 139 (n_args=50 ldc-range slots)
```

4 failures against the old estimator; 0 against the new one. The fix is
derived from the encodings, not tuned until a fixture passed:
`POOL_PER_LIT=2` for unique lits and non-`__DEFAULT` tags, `POOL_PER_LDC_INT=1`
for unique out-of-short slot indices including join params.

| hole | before | after |
|---|---|---|
| CASE 23 tags | 72 vs 73 (−1) | 118 vs 73 (+45) |
| JUMP 50-arg ldc-slot | 72 vs 139 (−67) | 172 vs 139 (+33) |
| JUMP 300-arg ldc-slot | 72 vs 639 (−567) | 672 vs 639 (+33) |

## Margins, including the thin one

Minimum **pool** margin across the enumerated set: 23, at the kitchen-sink
form (76 vs 53). Minimum **code** margin: 11, at `RETURN 0` — that is
`COST_OVERHEAD(8) + COST_RETURN_BASE(8) = 16` against 5 emitted bytes. Thin
but positive, and recorded here because a margin of 11 is a fact a later
change could erase silently.

## Bound, and what is not covered

N≈40 enumerated fixtures passing bounds a defect rate at ~3/40. It does not
prove the estimator correct. `ExhaustiveEstimateBoundTests` walks `Op`'s
union and `ADMITTED_FORMS`, so a new constructor or a new apply form without
an explicit cost now fails the suite — the enumerated set can no longer
silently fall behind the type.

Not covered: `MAX_EXPR_DEPTH=4096` nested emit (that tree exceeds
`METHOD_CODE_MAX`; depth 16 was the variation), class-level pool
sharding/renaming, Java-stack depth of chained shard `invokestatic`,
`StackMapTable` (not counted in `code_length`), the UTF-8 length of generated
class names, multi-binding class pool sharing, `goto_w` vs `goto` (every
offset here fits a signed short), and a hostile `OpApply` outside
`ADMITTED_FORMS` (`COST_APPLY=64` is unmeasured).
