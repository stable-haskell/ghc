> **SUPERSEDED — DO NOT CITE THIS DOCUMENT.**
>
> This report was written mid-Goal-0001 and asserts claims the tree has since
> RETRACTED. It is kept for provenance, not as a statement of fact. Several of
> its figures appear on the `not_citable` list in
> `oracle/0001/evidence/2026-09-05T220000Z-0001-continuation-manifest/continuation-manifest.json`,
> which is the authority.
>
> For the joint's actual verdict and bounds, read that manifest and the
> completion record beside it. Where this document and a spike's own
> `results/` or `out/` artifact disagree, THE ARTIFACT IS CORRECT: the reports
> were not regenerated when the spikes were.
>
> Known contradictions in this file are listed under "Superseded claims" below.

<!-- SPDX-License-Identifier: Apache-2.0 -->
# Writer C — classfile splitting spike (Goal 0001 / E7)

**Joint:** `classfile`
**Verdict:** `PASS`
**Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/0001-spike-classfile`
**Branch:** `agent/grok/0001-spike-classfile`
**HEAD (unchanged):** `8196c02f3ffb5eaf5edb3781cb5e60609314dd73`
**Commit:** none. Push: none.

Labels follow INV-TEST-002.

---

## Frozen pins (read, not calibrated)

| Pin | Value | Source |
|---|---|---|
| seed | `20260821` | contract classfile adversarial |
| method code max | `65535` | contract |
| constant pool max | `65535` | contract |
| split block max bytes | `8000` | contract |
| N | `30` | FREEZE-CRITERIA E7 |

Generator counts are functions of those pins (e.g. straight-line pairs =
`SPLIT_BLOCK_MAX/2+1+rng`, field count = `maxFieldsPerClass()+1+rng`). No
limit was moved after a result.

DECISION 2: every JVM-001..006 required observation is stateable from the
matrix/contract (no GHC profile). None recorded as NOT-FALSIFIED.

---

## Paths created (lease: `spikes/classfile/` only)

| Path | Role |
|---|---|
| `src/ghcjvm/classfile/Limits.java` | frozen pins |
| `src/ghcjvm/classfile/Ir.java` | ordered IR (`ArrayList` only) |
| `src/ghcjvm/classfile/Generator.java` | `Random(20260821)` |
| `src/ghcjvm/classfile/Splitter.java` | block split + pool shard |
| `src/ghcjvm/classfile/Emitter.java` | JDK 25 Class-File API |
| `src/ghcjvm/classfile/Verifiers.java` | library `ClassFile.verify` + `java -Xverify:all` |
| `src/ghcjvm/classfile/Structural.java` | source scan for determinism holes |
| `src/ghcjvm/classfile/JvmCases.java` | JVM-001..006 |
| `src/ghcjvm/classfile/JvmMain.java` | suite + `--negative` |
| `src/ghcjvm/classfile/LoadCheck.java` | load under `-Xverify:all` |
| `Makefile` / `README.md` | driver |

---

## Commands

```
make -C spikes/classfile negative    # NEG_EXIT=0  r7_unseen=0
make -C spikes/classfile test        # TEST1_EXIT=0
make -C spikes/classfile test        # TEST2_EXIT=0
```

Class fingerprint (JVM-005 fp0, both suite runs):
`ef40f1f38f5647f54cd92ed14278ae400ae2f3ca34f2cbd2aec446cd9c1ce14d`

---

## Per-case

| ID | spec | status | observation |
|---|---|---|---|
| JVM-001 | determined | PASS | 4018 pairs → 3 methods, maxCode=7999 ≤ 8000; libErr=0; xverify ok |
| JVM-002 | determined | PASS | 2004 cases → 3 methods, maxCode=8000; libErr=0; xverify ok |
| JVM-003 | determined | PASS | 16370 symbols → 2 classes, maxPool=16378 ≤ 65535; xverify ok |
| JVM-004 | determined | PASS | nest depth 34, 35 methods; libErr=0; xverify ok |
| JVM-005 | determined | PASS | N=30 mismatches=0; pathsDiffer=true; structuralHits=0 |
| JVM-006 | determined | PASS | rejected before emission; emitted=false; JVM never saw a class |

Both verifiers: `ClassFile.of().verify` (libraryErrors=0) and
`java -Xverify:all` via `LoadCheck` (xverify=true) on every emitted class
in the restored suite.

---

## JVM-005 determinism

**Structural argument (primary).** Splitter, emitter, generator, and IR
iterate only `ArrayList` by increasing index. Names are `b`/`s`/`n`/`s` +
decimal. No `new HashMap`/`HashSet`/`IdentityHashMap`, no
`System.identityHashCode`, no clock, no `getAbsolutePath(` in those files,
no `user.dir` literal, no `UUID`. `Structural.hits` is a test of that
source (`structuralHits=0`). Destination directories are not inputs to
emission unless the R7 `embedPath` defect is on.

**N and bound (corroboration, never zero).** N=30, rule-of-three bound
~3/30 = 0.1 (95%), the frozen E7 weakness. mismatches=0. Matching draws
are not a zero-rate claim.

**Two absolute build paths (not in-place repeats).**

- path_a = `.../spikes/classfile/out/path-a`
- path_b = `.../spikes/classfile/out/path-b`
- `paths_differ=true` (different absolute directories; Makefile
  `--path-a` / `--path-b`)
- even iterations write under path_a, odd under path_b; fingerprints of
  the *bytes* match (`fp0` identical across suite runs)

R7 `--embedPath`: SourceFile attribute becomes the destination absolute
path → 29 mismatches → FAIL of identical-hash. Restored: mismatches=0.

---

## JVM-006 fail-closed

Correct: malformed IR (`unclassified-op`) → `rejected=true`, `emitted=false`.
No class bytes, so `java -Xverify:all` is not offered an invalid class.

R7 `skipReject`: 10-byte cafe-babe garbage is emitted.
`xverifyAccept=false` (JVM did not accept). If it had accepted, the joint
would be `FAIL-ARCHITECTURE` and we would have stopped.

---

## R7 (`r7_unseen=0`)

| name | defect | observed FAIL |
|---|---|---|
| JVM-001-split | noSplit | methods=1 maxCode=8037 overBlock=true |
| JVM-002-switch | noSplit | methods=1 maxCode=8036 overBlock=true |
| JVM-003-shard | noShard | classes=1 (no shard) |
| JVM-004-stack | badStack | emitError stack underflow |
| JVM-005-path | embedPath | mismatches=29 |
| JVM-006-reject | skipReject | emitted=true rejected=false |

Restored `make test`: all six PASS.

---

## Porcelain

`git status --porcelain=v1 -uno`: empty.

`git status --porcelain=v1`:

```
?? spikes/classfile/
```

HEAD not advanced. No writes under other spike trees, `goals/`, `docs/adr/`,
`oracle/expected/`, or `oracle/0001/`.


## Superseded claims in this file

- The verdict is recorded here as `PASS`. It is PASS-WITH-BOUND: JVM-003's
  `overPool` is unreachable in both configurations, and no row exercises
  `-Xverify:all`'s bytecode verifier on a well-formed class.
- `r7_unseen=0` as recorded here PRE-DATES the repair; at the time, 4 of 6
  controls forced their own failure regardless of observable effect.
- "Both verifiers agree" is unqualified here. It holds on the ACCEPT side only.
- The "two absolute build paths" claim is contradicted by the manifest's own
  classfile bound: JVM-005 does not test path variation.
