# Raise-trio fixtures (Goal 0024 P4, C4)

Routing: `HsException(USER, RtsExceptions.<underflow|overflow|divZero>())`
via `Fiber.raise` -> `Abi.RAISE`, `ireturn`, no delivery (control-effect;
mirrors `raise#`/tagToEnum placeholder pattern). Spec (coordinator-owned):
`(1,1,[VOID],[LIFTED])` + `resultRepPoly(.,0)` + `isControlEffect`.

## Haskell sources (differential corpus, coordinator runs FE)

- `RaiseExec.hs`: six entries. Caught (`catchUnderflow`, `catchOverflow`,
  `catchDivZero`) answer 7 via a `seq`-only handler (handler runs,
  WHNF-observed, no match). Uncaught (`uncaughtUnderflow`,
  `uncaughtOverflow`, `uncaughtDivZero`) exit 1; stderr carries the PINNED
  Show text (`arithmetic underflow`, `arithmetic overflow`,
  `divide by zero`). Every trio site is NOINLINE + arg-derived so it
  survives at -O0 and -O1; tests refuse vacuous runs.
- `RaiseHeldCatch.hs`: HELD typed-catch discipline (mirrors
  `TagEnumTypedCatch.hs` ER-7). `catchPoly*` (polymorphic `seq`-only)
  and `catchSomeDivZero` (`SomeException`-ascribed, argument-ignoring)
  each answer 7. NO typed-`ArithException` claims; matching faults;
  XU-D5 owed.
- `RaiseFloat.hs`: imprecise (`botDiv`) cases. `floatOut` (`let`-floated
  `raiseDivZero#` forced under both branches) and `dupBranch`
  (branch-duplicated `underflow`/`overflow`) are caught and answer 7.

Build (coordinator, post-wiring): frontend `--jstg-out` at -O0/-O1,
assert `"name":"raise<Underflow|Overflow|DivZero>#"` survives in JSTG,
compiler `--jar`, link, launch with `timeout 120` + `-Xmx1g`
(see `run-raise-check.sh` for limits). Native oracle: pinned GHC;
compare stdout/stderr/exit (uncaught rendering byte-equality).

## Hand-shaped JSTG (Admission; producer labelled, never FE output)

Compact single-line JSON (the Java reader rejects whitespace). Positive
shapes admit post-wiring (exit 0, no refusal); plants refuse (any
refusal pre-wiring is `not supported`; post-wiring PR-3/PR-7):

- `raise-underflow-good.jstg.json`: `raiseUnderflow# void#` at a lifted
  site (`result_reps:["lifted"]`, the JSTG-V2 §8 representative).
- `raise-overflow-good.jstg.json`: same for `raiseOverflow#`.
- `raise-divzero-good.jstg.json`: same for `raiseDivZero#`.
- `pr3-arity-0.jstg.json`: zero args (PR-3 arity).
- `pr3-arity-2.jstg.json`: two `void#` args (PR-3 arity).
- `pr7-arg-int.jstg.json`: `Int#` literal arg (PR-7 lane; VOID expected).
- `pr7-result-void.jstg.json`: elided (`[]`) result (PR-7; LIFTED expected).

Run (post-wiring): `java -Xmx1g -cp <compiler>:<rts>
ghcjvm.compiler.Main --jar <out> <doc>`; assert exit 0 vs refusal.

## Check + runner

- `jvm/compiler/test/ghcjvm/compiler/RaiseCheck.java`: RTS + family maps
  (placeholders WHNF/singleton/distinct, TopHandler PINNED texts,
  `Fiber.raise` -> `RAISE`, emitters + `controlEffects`, HELD asserts).
  Run: `timeout 120 java -Xmx1g -cp <rts>:<compiler>:<check>
  ghcjvm.compiler.RaiseCheck`.
- `run-raise-check.sh`: focused runner with the pinned limits.

## Held items

Typed `ArithException` matching (`catch (e :: ArithException)`,
`fromException`/`cast` on placeholders) waits for exception-roots CP-2
retirement (XU-D5). No typed-catchability claim until then. No ADR needed.
