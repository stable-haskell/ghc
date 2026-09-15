# Goal 0005 review round A, pin e4b3ed1d — the reviewer's findings (condensed, reviewer's claims)

Verdict reported: CRITICAL 0, HIGH 1, MEDIUM 10, LOW 3. Read-only; no builds.

1. HIGH (AC1): `ltChar#`/`leChar#`/`gtChar#`/`geChar#` compare signed
   (`jvm/compiler/src/ghcjvm/compiler/Primops.java:423-426`, `signedCompare`);
   GHC 9.14 compares unsigned (`StgToCmm/Prim.hs:1470-1473`, `MO_U_*`).
   Input: `entry n = ltChar# (chr# n) 'm'# +# 2# *# gtChar# (chr# n) 'm'#`,
   ARGS -1. Native 2, JVM 1, at both levels.
2. MEDIUM (AC1): the classifier's `SHIFTS` (`goal0005_classify.py:43-44`)
   lists only word-size shifts, so a sized shift with an out-of-range count
   (e.g. `uncheckedShiftLInt8# n 40#`) counts as well-formed.
3. MEDIUM (AC1): the P04 predicate (`goal0005_classify.py:474-475`) counts
   default, literal and data alternatives across the whole program, including
   unboxed-tuple alternatives. A primop case's default plus two
   single-alternative tuple matches classifies as P04.
4. MEDIUM (AC1): the §7.1 rule that a floating result reaches `entry`'s result
   through `castDoubleToWord64#`/`castFloatToWord32#` is not implemented.
5. MEDIUM (AC7): the audit (`goal0005_audit.py:135-156`) misses a constructor
   worker of arity > 0 used as a value.
6. MEDIUM (AC2): N08 has no continuation case; `Codegen.java:1059`'s capacity
   check for a case continuation is never exercised.
7. MEDIUM (AC2): the too-deep refusal (`compiler Main.java:79-82`) names no
   input.
8. MEDIUM (AC2/AC5): an RTS ABI mismatch exits 3 (`Linker.java:66-71`), but
   USAGE lists it under no status.
9. MEDIUM (AC2/AC5): F2 checks call arguments only, not results
   (`Admission.java:480-488`, `Linker.java:188-190`). A stale caller matching
   `I# x` on a callee now returning Int# compiles and fails at run time.
10. MEDIUM (AC1, §7.4): `tests/goal0005/test_order.py` keys the adding commit on
    CATEGORY instead of EXPECT or the expected outputs, and never asserts the
    counted totals.
11. LOW: the classifier docstring names a nonexistent `sum_in_source`.
12. LOW: freeze §7.1's claim that magnitudes stay below 2^170 is false.
13. LOW (AC5): no make-check test asserts that a counted P12 program meets R2.

Reviewer's uncovered list: no builds or JVM runs; about 25 of 67 sources read;
runtime (Fiber, Dispatcher, Con, Info) not reviewed; the frontend and jstg2
reviewed only in dcfb5cbc's diff; NaN payloads not checked; the declared
A3/A4/F6/F8 not re-examined; the within-category bound accepted.
