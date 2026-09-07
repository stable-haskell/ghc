<!-- SPDX-License-Identifier: Apache-2.0 -->
# A′ instrument 2: the import audit, with its artifacts

Landed per the Fable review of decision §11, which recommended three
instruments before any criteria revision. This is the second and the one the
review said kills a class rather than a spelling.

**This directory exists because `57415a87` did not.** That commit recorded a
SURVIVED/KILLED measurement as prose with no script and no log, and the review
refused it. Every number below has a file here.

## The instrument

`patches/ghc/jstg/test_import_audit.py` runs each of the seven shipped
subcommands and records every module loaded **from inside the repository**,
then asserts that set is within `PERMITTED_LOADS`.

The question it asks is not *where may code live* — that is what rounds 11–18
lost nine times — but *what did the tool actually load*. A codec must be
imported to compute anything, whatever it is named and wherever it is stored.

## Demonstrated against a working evasion

The planted second model is round 18's `test_`-named class: a codec in
`test_wireformat.py`, which `ADAPTER_MODULES` exempts by name, carrying a real
`unittest.TestCase` so it is genuinely a test module. `cli.py` calls it on the
default `pretty` path and writes the bytes to a file.

It is a **working** encoding, not a stub (`payload.bin`, `payload.txt`):

```
exit status     0
payload         1688 bytes
sha256          a04d7aaad07ea2c15fc2feaa234f9bfc3958a2c03c29a50a9eec197b9971c61a
magic recovered GHC-JVM-ADAPTER-BUNDLE-v0
fields encoded  38
control bytes   37
```

Results, one log per guard:

| guard | rc | |
|---|---|---|
| `test_single_model` (syntactic) | **0** | blind — the `test_` exemption |
| `test_cli_surface` (runtime, stdout) | **0** | blind — the payload never touches stdout |
| `test_import_audit` | **1** | **caught**, one failure, no crash |

## Two honest limits, both found by testing rather than by argument

1. **A codec that is never called is not caught.** My first attempt defined
   `_second_model` without invoking it; `test_wireformat` was therefore never
   imported and the audit passed. The bound is *code paths reached by the
   audited invocations*, which is exactly the "input coverage" bound the review
   named. It is stated in the test's docstring rather than implied.
2. **My first codec crashed** (`headers` holds tuples, not strings), so no
   payload was written. The audit's crash control fired and said so — that
   control exists because of review 983's WA2, where a crashed invocation was
   counted as a clean observation. Had it not fired I would have recorded a
   kill that never happened.

## What this does not do

It does not decide R1.6. A second model reachable only under inputs this test
does not supply is outside its bound. Instruments 1 (exact-bytes goldens over
stdout **and stderr**) and 3 (per-subcommand option pin) are still to land, and
together they narrow the bound to inputs outside the frozen corpus and seed.

## A note against myself

`ROOT` in the new test was written `HERE.parents[3]` and resolved one directory
above the repository — **the identical defect I fixed in review 983 H4 an hour
earlier**, in a file I wrote knowing about it. The vacuity control
(`test_the_audit_observes_something`) caught it immediately. That is the whole
argument for writing the control first.
