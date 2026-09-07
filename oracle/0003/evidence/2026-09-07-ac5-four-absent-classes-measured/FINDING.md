<!-- SPDX-License-Identifier: Apache-2.0 -->
# §7's four ABSENT classes, measured rather than estimated

§7 prices AC5 as *"2 of 8 today, 6 of 8 after work in `refuse.py` with
constructed fixtures"*. That estimate rests on the four ABSENT classes being
**visible** in the adapter dumps. They are. This measures whether visible means
**rejectable**, which is a different question and the one the price depends on.

Read-only throughout. Nothing in the adapter changed.

## 1. Presence is not rejection: 6 false positives

Per-module token counts over the seven adapter dumps
(`per-module-token-counts.txt`):

| module | arity | RuntimeRep | case/tag | control-flow | must |
|---|---|---|---|---|---|
| C1Prim | 1 | 0 | 6 | 0 | ACCEPT |
| C2Data | 3 | 5 | 2 | 2 | ACCEPT |
| C3Clos | 4 | 0 | 0 | 3 | ACCEPT |
| C4Rec | 4 | 0 | 4 | 14 | ACCEPT |
| C5Unar | 2 | 0 | 2 | 0 | ACCEPT |
| C6Xmod | 1 | 0 | 1 | 2 | ACCEPT |
| **C7Reject** | 1 | 0 | 0 | 0 | **REFUSE** |

Every construct appears in modules that must be **accepted**, and the one
module that must be **refused** has the fewest. A rule keyed on presence fires
on all six accept-modules. So the four classes cannot be closed by detecting
the construct; a rule must decide the construct is **ill-formed**.

## 2. The obvious well-formedness rule is UNSOUND, and the corpus proves it

The dumps carry enough to try: `Arity=N` declarations, parameter lists
`\r [p…]`, and call sites. The natural rule is *declared arity equals the
lambda's parameter count*. Measured over all seven dumps
(`arity-invariant-measurement.txt`):

```
binders paired with a parameter list : 16
declared arity == parameter count    : 14
mismatches                           : 2      <- both in C5Unar
```

Both "mismatches" are real and both are in a module that **must be accepted**:

```
C5Unar.swapTup :: (# Int#, Int# #) -> (# Int#, Int# #)
[GblId, Arity=1, Unf=OtherCon []] =
    {} \r [us us] (#,#) [us us];
```

`Arity=1` with **two** parameters. An unboxed tuple argument is **unarised**
into one parameter per component while the source-level arity stays 1. C5Unar
is the corpus's unarisation module; this is the shape it exists to carry.

So the obvious rule yields **2 false positives on a must-accept module**. A
sound arity check has to be unarisation-aware — it must know each type's
unarised width — which is materially more than "work in `refuse.py` with
constructed fixtures".

## 3. What this does and does not change

**Confirmed from §7, independently:** safe-point and trace-descriptor score
**zero** on every token either concept would leave, across all seven dumps.
Two of eight are impossible under any reading, as §7 says.

**Corrected:** the step from "visible" to "rejectable" is not free for the four
ABSENT classes. §7's "6 of 8 after work in `refuse.py`" should be read as an
estimate that has not been costed, not a measured figure. This does not decide
§7 — the fork is still which reading of AC5 binds — but it prices the adapter
branch more honestly, and it is the branch a reader would otherwise assume is
cheap.

**Unchanged:** under the freeze's stricter reading (the *validator* refuses),
none of this is reachable anyway, because the validator sees only the digest.

## Instrument notes, both self-inflicted

1. My first census globbed `*dumps*.txt` and read three unrelated
   `bundle-run*-dumps.txt` files, reporting **zero occurrences of everything**
   including `case`, which §7 measures at 13. The real dumps are
   `C[1-7]*-stg.txt`. A zero that contradicts a recorded measurement is an
   instrument failure, not a discovery.
2. My first arity regex used `[^\]]*` around `Arity=`, which stops at the `]`
   inside `Unf=OtherCon []` and matched **zero binders** in files that visibly
   contain them. Same lesson, twice in one sitting.

Both were caught by the null-is-a-result rule: a zero was disbelieved and
checked rather than reported.
