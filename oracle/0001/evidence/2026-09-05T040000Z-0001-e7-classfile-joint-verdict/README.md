<!-- SPDX-License-Identifier: Apache-2.0 -->
# E7 classfile joint — verdict: PASS

`ac6: false`. JVM-001..006. **The only PASS among Goal 0001's six joints**, and
therefore the one scrutinised hardest.

## Verdict

**`classfile` = PASS.** All six cases determined by the frozen documents and all
six pass. Verified in the MAIN checkout: `make -C spikes/classfile test` exit 0,
`joint=PASS`; `make negative` exit 0 with R7 controls observed failing.

| case | observation |
|---|---|
| JVM-001 | 4018 pairs -> 3 methods, maxCode=7999 <= 8000, libErr=0, xverify ok |
| JVM-002 | 2004 cases -> 3 methods, maxCode=8000, libErr=0, xverify ok |
| JVM-003 | 16370 symbols -> 2 classes, maxPool=16378 <= 65535, xverify ok |
| JVM-004 | depth=34 -> 35 methods, badStack=false, xverify ok |
| JVM-005 | N=30, mismatches=0, pathsDiffer=true, structuralHits=0 |
| JVM-006 | rejected=true emitted=false **xverifyAccept=false** |

Both verifiers were run, as the goal requires: the library `ClassFile.verify`
AND `java -Xverify:all`. They agree on every case.

## JVM-005 determinism — and a stronger result found during the merge

The spike's own test compares `out/path-a` against `out/path-b`, reporting
`N=30, mismatches=0, rule-of-three-bound~=0.1, pathsDiffer=true,
embedPath=false, structuralHits=0`, fingerprint
`ef40f1f38f5647f54cd92ed14278ae400ae2f3ca34f2cbd2aec446cd9c1ce14d`.

Those two paths differ only in their final component, both under one tree — a
weaker variation than the row deserves.

**The merge produced the stronger test by accident and it holds.** The identical
fingerprint `ef40f1f3…` was produced from two genuinely different absolute
directory trees:

```
/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/0001-spike-classfile/spikes/classfile/...
/Users/angerman/Projects/zw3rk/jvm-ghc/spikes/classfile/...
```

Different roots, different depth, different path length — same bytes out.

**The bound is still ~3/30 ≈ 10% and is NOT a claim of zero.** It is recorded as
`rule-of-three-bound~=0.1` in the artifact itself, so it cannot be rounded away
in prose later.

## The structural argument, verified beyond the spike's own scanner

`Structural.java` scans five emission-path files (`Splitter`, `Emitter`,
`Generator`, `Ir`, `Limits`) for forbidden needles: `new HashMap`/`HashSet`/
`IdentityHashMap`/`WeakHashMap`/`Hashtable`, `System.identityHashCode`,
`currentTimeMillis`, `nanoTime`, `UUID.`, `getAbsolutePath(`, `"user.dir"`,
`System.getenv(`. Result `structural=[]`.

That check is TEXTUAL, so the supervisor probed its gap independently: `Map.of`,
`Set.of`, `Collectors.toMap`, `Collectors.toSet`, `groupingBy`, `entrySet()`,
`keySet()`, `values()`, `stream()` — every construct that introduces unordered
iteration WITHOUT matching a needle.

**Zero hits.** The emission path's only collection is `new ArrayList`, 18
occurrences, nothing else. So determinism does not rest on ordering an unordered
structure; there is no unordered iteration in the emission path to order.

The six files the scanner does not cover (`JvmCases`, `JvmMain`, `LoadCheck`,
`Options`, `Structural`, `Verifiers`) are the harness, not the splitter —
correct scoping rather than an omission.

`embedPath=false` is the load-bearing property: the absolute path is not
embedded in output at all, which is stronger than embedding it consistently.

## JVM-006 fails closed, and that is tested

`rejected=true emitted=false xverifyAccept=false
reason=malformed: unclassified-op`. The malformed input is rejected BEFORE
emission, and the R7 control confirms that when rejection is skipped the emitted
class is **not** accepted by `-Xverify:all` — so the fail-closed property is
demonstrated in both directions rather than asserted.

JVM-006's falsifier is "invalid class reaches JVM". It did not fire.

## Frozen thresholds obeyed

Seed 20260821, method code max 65535, constant pool max 65535, split block max
8000 — all read from the contract and echoed in the artifact. `maxCode=7999` and
`maxCode=8000` sit at the boundary without crossing it; `maxPool=16378` is well
inside 65535. No threshold was calibrated.

## R7

`r7_unseen=0` — every assertion observed failing with its defect reintroduced,
asserted mechanically. Controls fired for JVM-001-split, JVM-002-switch,
JVM-003-shard and the rest.

This is now the third joint from this author carrying the `r7_unseen=0`
meta-check, after the E1 review found the reachability tracer had only one real
control with 8 of 14 mutants surviving.
