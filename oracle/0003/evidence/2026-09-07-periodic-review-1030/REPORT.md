<!-- SPDX-License-Identifier: Apache-2.0 -->
# Periodic review 1030 — the Goal 0004 backend kernel

Fresh reviewer, no prior context, read-only, over all 3,502 lines of the new
kernel. Every finding carries a mutation and observed output; the reviewer ran
its own harness controls first and showed the harness discriminates.

**Verdict: 6 HIGH, 5 MEDIUM, 4 LOW. The kernel is not sound.**

This is why the review ran before step 6 rather than after.

## HIGH-1 — a whole alphabet element cannot be emitted (verified by me)

A block ending in a `Case` fails to build:

```
IllegalArgumentException: Detected branch target out of bytecode range
  at bytecode offset 50 of method pickSum$s0(Bank)
```

`emitCase` binds its `after` label at end-of-code while each alt ends with
`goto after` **after** a `return`. It only emits when a join happens to follow.

`test_lower.py::test_unboxed_sum_case` lowers exactly this fixture and **never
emits it**. `emit.py` says "the rest are emitted and verified". That is false,
and it is R4.2's unboxed sum — a member of the frozen alphabet.

**FAIL-IMPLEMENTATION.** Step 6 cannot proceed over an emitter that cannot
emit a case.

## HIGH-2 — class-per-module is claimed; one-class-per-block is built

`names.py` and the naming doc §1 fix `class = ghcjvm.p{profile}.{module}`.
`Emit.emit()` writes one class **per block**, each carrying the module's class
name, so two bindings of one module collide:

```
LinkageError: attempted duplicate class definition for ghcjvm.pab…ab.C1Prim
```

The manifest's duplicate rule is by *qualified* name, so it passes while the
artifact collides. A frozen document cited and not met.

## HIGH-3 — Jump and `(#,#)` copy only the long lane

Both use `copyLong`; slots are untyped in the IR, so a boxed argument arrives
`null`:

```
NullPointerException: Bank.getObj(int) is null  at C4Rec.parity$s0
```

The reviewer scoped this honestly: the tuple case is a bound (the corpus
`(#,#)` is Int#-only), the **jump** case is not declared anywhere.

## HIGH-4 — AC2 has no instrument at all

No N, no bound, no non-reproducible-build control. Two mutations ship green:
`SourceFile = user.dir + nanoTime()` (a **path and a clock** in the artifact —
R3.5's class, in the emitter) and join emission ordered by `hash()`.

The naming doc §4 says the build "is run N times from clean". **Nothing does.**
The reviewer then ran it: 40 clean emits per fixture, fresh cwd/TMPDIR/
PYTHONHASHSEED, 1 distinct hash each — bounding variation at ~7.5% and
establishing no zero, exactly as the freeze requires.

## HIGH-5 — the execution test never observes execution

`test_emitted_add_runs_and_adds` prints result **slot indices**, never values.
So `+#` emitting `lsub` ships green. `_Slots.alloc()` never incrementing ships
green — result components alias, and `test_slot_identity` (which I added for
this exact class) checks params and args while **counting** dests. Renaming
`getDouble` at all three sites ships green: nothing executes `+##`, `D#` or
unbox-D#.

## HIGH-6 — `<clinit>` is enforced in the emitter, not the loader

A javac-built class with a working `static {}` passes through `Launch --bytes`:
`clinit-ran=1 CAF=42`. And `Launch` without `--bytes` uses `Class.forName` on
the app loader, so `Loader.check` never runs. The Loader's own javadoc —
"Generated classes enter the JVM only through here" — is false for the launcher
shipped beside it.

## What held, from real attempts

Manifest directionality (both directions fail their controls); slot identity
for parameters and apply args; `<clinit>` emitted unconditionally on the
swapTup fixture; lookupswitch tag sorting. AC7 holds *empirically* — 51 tests
pass with `PATH=/var/empty JAVA=/nonexistent` — though its enforcing test is
only a grep.

## The pattern, again

Every HIGH except HIGH-1 is the same shape this project has recorded eleven
times: **an instrument measuring something adjacent to the property it names.**
Slot counts instead of slot identity. Result indices instead of results. A
grep instead of a boundary. A rule checked on the qualified name while the
artifact collides on the class name.

## Consequence

Step 6 is **blocked**. The next work is repair, not splitting.
