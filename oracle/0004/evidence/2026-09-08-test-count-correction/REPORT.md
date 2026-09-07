<!-- SPDX-License-Identifier: Apache-2.0 -->
# Correction: the backend test counts in several commit messages are wrong

Measured 2026-09-08 at `89723d3c`:

```
main checkout    make backend-tests   Ran 215 tests   OK
.worktrees/…     make backend-tests   Ran 200 tests
```

**A 15-test gap in the same suite.** The worktree lacks `.cache/`, which is
gitignored, so fifteen tests do not run there.

## What went wrong

Commit messages from `9971a2bd` onward cite backend test counts — 184, 190,
194, 197, 201 — taken from the delegate's report of its **worktree** run.
Those numbers are real measurements of a weaker suite, quoted as if they
described the main checkout.

Two later messages are wrong a second way. `b61850ee` says 222 and
`89723d3c` says 225; both came from a grep of the gate log that matched the
**first** line of the form `Ran 2NN tests`. That line is a different suite
entirely and reads 222 in every gate run this session, before and after
adding tests. A number that does not move when the thing it counts moves is
not measuring that thing.

The true progression, read from the backend suite's own line in the gate
logs: 206 at `ready11`–`ready15`, 212 at `ready16`, 215 at `ready17`.

## What is and is not affected

**Unaffected:** every `make ready rc=0`, every `FAILED`/`ERROR` count of
zero, and every mutation control quoted in those commits. Those were captured
without pipelines, as the standing rule requires, and each control was re-run
by the governor in the main checkout. The gates were green and the fixes are
real.

**Affected:** the test-count figure in those messages, and nothing else. The
counts understate the suite rather than overstate it, which is the harmless
direction — but a wrong number in a permanent record is a wrong number, and
the direction is luck rather than method.

History is not rewritten to hide this. The counts stand in the messages and
this note stands beside them.

## The instrument that lied, and the fix

This is the hazard the supervising goal names explicitly: *"A delegate's
green gate from a worktree is WEAKER than the main tree's: `.cache/` is
gitignored and absent there, so tests skip silently. Re-establish every gate
in the MAIN checkout before citing it."* I re-ran every **gate** in the main
checkout and re-verified every **control** there, then quoted the delegate's
**count** anyway — treating one number in the report as free of the doubt I
had applied to all the others.

The rule going forward: a test count is a measurement like any other. Read it
from `make backend-tests` in the main checkout, or from the backend suite's
own labelled line — never from the first regex match in a gate log, and never
from a delegate's report.
