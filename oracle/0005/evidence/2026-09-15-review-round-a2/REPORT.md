# Goal 0005 review round A2, pin aa95f0fc — the reviewer's report (as returned)

Reviewer: a fresh read-only general-purpose agent with the validated task file
`task.json` in this directory and the adversarial-reviewer role, working from
the governor's round prompt at `aa95f0fc`. Its probes were kept in a temporary directory on the
governor's host (`exp/`, 205 MB); the governor copied the probe sources it
reproduced into its own evidence.

Verdict reported: CRITICAL 0, HIGH 3, MEDIUM 0, LOW 1, bounded by its coverage.

## Findings

### A2-1 HIGH — the new result pass crashes the compiler on a well-formed program
- Criterion: AC1. Freeze §1: a build failure where native gives output; a crash with an undocumented exit status.
- Location: `jvm/compiler/src/ghcjvm/compiler/Admission.java:527-528`, called from `:139` (added in 3217a684): `List<Rep> have = ((Closure) t.bind().rhs()).typeReps(); if (!have.isEmpty() && ...)`. JSTG-V2 V5.3 makes `type_reps` optional; it is absent when GHC gives the result type no representation, and `Reader.java:214` then returns null.
- Input: `RepPolyUsed.hs`, ARGS 5 — `loop :: forall (r :: RuntimeRep) (a :: TYPE r). Int# -> a` (recursing forever, NOINLINE), `entry n = case n <# 0# of { 1# -> loop n; _ -> n +# 1# }`. At the pin the classifier gives P01, P04, P07 and P08 at both levels, with no well-formedness errors; the audit over the 3a8e229e manifests is empty.
- Observable at -O0 and -O1: `ghc_jvm.py build` exits 4 with a Java stack trace (`NullPointerException: Cannot invoke "java.util.List.isEmpty()" ... at Admission$Check.callResult(Admission.java:528)`); the compiler run directly exits 1 (USAGE documents 0/2/3/4). Native prints 6. The 3a8e229e compiler compiles the same documents (exit 0) and the program prints 6 at both levels. A variant (`RepPolyNeg.hs`) crashes the same way at -O0.
- Smallest check: compile RepPolyUsed's documents at both levels, expect exit 0 and output 6; skip the comparison when either side has no representations.

### A2-2 HIGH — the same pass refuses one consistent build as stale
- Criterion: AC1.
- Location: `Admission.java:528-530`; `Inconsistent` refuses the whole program (`Main.java:73-75`), even for a binding `entry` does not reach.
- Input: `LevPolyUsed.hs`, ARGS 5 — `pick :: forall (l :: Levity) (a :: TYPE ('BoxedRep l)). Int# -> a`, used like `loop`; `get k = case k <# 0# of { 1# -> pick k; _ -> A k }`; `entry` matches on `get n`. Classifier: P01, P04, P07, P08 at both levels, no errors.
- Observable: compiler exit 3, build exit 4. -O0: `call of LevPolyUsed.pick#0 returns representations [boxed], and its caller returns [lifted]`. -O1: `LevPolyUsed.$wget: ... returns representations [boxed], and its caller returns [int]`. Native prints 6; the 3a8e229e compiler builds it and it prints 6 at both levels.
- Shared note (A2-1, A2-2): both inputs need a representation- or levity-polymorphic result, which only a diverging function has. They are well-formed under §7.1 and the pin's instruments, and they built and ran before the repair. No test covers them.

### A2-3 HIGH (by G2's grading) — stale documents are still accepted when a lifted type changes
- Criterion: AC2, AC5; freeze §11 F2 ("closed") and G2.
- Location: `Admission.java:320-322` (`valueVar` accepts another program module's static unchecked), `:462` (every global argument's representation is `[lifted]`), `:580-588` (the call check compares representations only), `:248-270` (`agree` checks only constructors the caller's own document describes).
- E5b: stale Lib `x :: T; x = B 5#`, stale Use `case x of { A a -> a +# 1000000#; B b -> b +# n }`; current Lib `x :: U; x = U 100#` (T unchanged). Stale Use document with the current Lib document, at both levels: compile exit 0, run exit 0, output `1000100` (U's value read as the stale `A` alternative); the current pair prints 107.
- E3b: `get`'s parameter type changed from `T` to `U` (both one-field); the stale Use calls `get (A n)`: compiles, prints 7 where the stale library gave 1007.
- Fault variants E3 and E5: compile exit 0, then fault exit 4 ("no case alternative matched"; "ClassCastException Con$W2 cannot be cast to Con$W1").
- Grading: a stale document is not §7.1 input; HIGH because the governor graded G2 HIGH for the same class. The governor should confirm or regrade.
- Smallest check: E5b can be refused from the documents (compare the case's `alt_type.tycon` with the tycon of the static's constructor in the defining module). E3b cannot be seen without type information JSTG v2 lacks: a declared bound or a spec change.

### A2-4 LOW — round A finding 12's declaration cites a measurement that does not exist
- Location: `oracle/0005/AC-STATUS.md:96`; `docs/testing/GOAL-0005-FREEZE.md:125` ("no infinity or NaN arises").
- Observable: no P02 program produces or casts an infinity (all six sources read); infinities and NaNs occur only as literal case arguments in P04DoubleLitCase and P04FloatLitCase. Under §7.1 a NaN also arises. The bound itself holds on a probe: `P02NanBits.hs` (classifier-clean) produces Float# +inf, a Float# NaN with negate and fabs, and a Double# NaN from `sqrtDouble# -1.0##`, cast to bits; the JVM matched native at both levels (-9211831833379995648).
- Smallest check: correct the record to cite a real measurement. LOW: the shipped result was not wrong.

## Checked, no finding (reviewer's summary)
- Classifier sweep at the pin (69 programs, both levels): the 68 recorded verdicts byte-identical to `verdicts-after.json`; every primary confirmed, no well-formedness errors; all 7 P04 programs keep P04; the compiler lowers only the 5 word-size shifts; every floating-family primop the compiler lowers is covered by the floating rule; each `test_round_a_instruments.py` assertion fails without its repair (read).
- H1: the iterative `staticValue` keeps the recursive messages and order (read); a two-module 3,000-link chain under `-Xss256k` printed 3005 at both levels in 3.5–3.8 s.
- H2: the `calls` walk is conservative; only P10LocalRefLoop has a local self-tail loop, at both levels.
- G2's `agree`: a consistent cross-module build with records, a GADT and an existential compiles and runs (22 at -O0); a nullary constructor used as a value resolves to the defining module's static; a removed nullary constructor gets a typed link refusal (exit 3).
- Read only: M1, L2, L3, M4, L6, the compiler `Main.java` module-loop move; AC-STATUS category counts match the corpus (69 positive, 32 negative).

## Not covered (reviewer's list)
`make check`, the full corpora and red-first reruns of the new tests; the runtime and Codegen yield paths other than `selfTailCall`; the frontend, jstg2, determinism (AC6), bundles, the sandbox beyond reading L2; whether `sanitize_env` changes build output; `Linker.enter`'s quadratic `static_defs` scan beyond 3,000 links; stale-document calls in tail position of a case or let scrutinee (read only); stale types from other units; the finding 6 and L4 declarations (accepted as recorded).

The reviewer removed its worktree (`git worktree remove`, rc 0) and left no process; the main tree was unchanged at aa95f0fc.
