<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 completion review 4 — no HIGH in the code

**Reviewer:** Fable 5.1. Read-only; two `git archive HEAD` copies for
mutations and probes; every mutation applied by Python with an asserted
single replacement and an asserted byte-for-byte restore. Pinned at
`107e8eda`. Authoritative suite: **226 tests, OK, rc=0**, main checkout,
leaving the tree unchanged (status, `git diff HEAD`, and 458 untracked-file
hashes identical to baseline).

**Verdict: NOT COMPLETE — but for the record, not the code.**

## HIGH-M: CLOSED, both halves

Entry points were enumerated **from source**, not from the commit message.
Every route into `ghcjvm.emit.Emit --in`: `emit_class` is the only subprocess
invocation; `emit_block` is a one-block wrapper over it; `encode_block` is
public but its only external caller feeds a plant that parses and never
emits; and no shell, Makefile or nix invocation exists. One path, and
`emit_class` now calls the checker unconditionally.

Three mutation controls, each reopening a closed defect:

| mutation | result |
|---|---|
| restore the `if any(c is not None …)` guard (M2) | 2 tests FAIL across two files, rc=1 |
| delete the final-shard rule (M1) | 3 tests FAIL, rc=1 |
| delete the join-body rule | 2 tests FAIL — **both paths**, rc=1 |

**No over-refusal of legitimate lowered blocks.** Structural argument:
`_lower_body` appends `OpReturn` unless the last op already terminates, and a
top-level `OpCase` only comes from the branching arm, whose every alt is
forced to end in `OpReturn`/`OpJump`; `_lower_join` forces the same on join
bodies. Measured: a random sweep over the admitted alphabet, seeds 4 and 5,
N=600 bindings → 437 lowered → 437 planned, accepted and emitted (325
single-shard, 112 three-shard) → **0 refusals**; 44 launched under
`-Xverify:all`, 0 `VerifyError`. Bound ~3/437.

One launch was a self-looping join the generator legally produced — a
non-terminating program, not a compiler defect, and reported as such rather
than folded into the count.

## Two undeclared instrument gaps

**MEDIUM-N.** Removing the `OpCase` descent from repair 13's rewritten
iterative `jump_targets` leaves the **whole suite green** — 226 tests, OK.
Nothing exercises a JUMP nested inside a CASE alt. The consequence is loud
(`IllegalArgumentException: unknown join k`), so the artifact is sound; but
repair 13 rewrote this function and left it unwatched.

**MEDIUM-O.** Repair 13's fake-home plants fixed the clean-CI vacuity
problem and made `cls.passwd_home` dead code. Deleting `_DENY_USERS` now
fails only a **string-presence** assertion. Behaviourally the line is inert —
a real path measured `fail` both with and without it, because deny-by-default
covers it. It defends only against a **future allow**, and an allow appended
*after* it is caught by nothing.

## The three ex-vacuous controls

All three now fail for the right reason: the inline admission route, the
recursion-limit restore in module order (marker 12345 vs raised 41460), and
deleting `_DENY_USERS` — though that last one fails textually, which is
MEDIUM-O.

## Why NOT COMPLETE

On the code: **no HIGH found**. The goal is incomplete because its record is:
the AC10 row graded FAIL-IMPLEMENTATION against a tree two commits old, the
AC9 prose contradicted its own row, the repair-introduced count was short by
one, two cited reviews had no evidence in the tree, and MEDIUM-N and
MEDIUM-O were undeclared.

## Main-checkout integrity — changed, not by the reviewer

Mid-review, an external actor staged four paths in the main checkout: the
sandbox write-bounding work from `.worktrees/0004-sandbox-write`. Staging
requires `git add`, which the reviewer never ran; its writes were confined to
the scratchpad. This was the governor integrating repair 14 while a review
was in flight. The review does not cover it, and it was committed at
`19743294` and needs its own review — the ledger's own lesson that a repair
round needs reviewing applies here.

## Not covered

Value-level correctness in the sweep (rc and verify only); Loader and soak
beyond the suite's N=20; determinism beyond N=20; Linux; other syscall
families; the HIGH-A and HIGH-H closures beyond the suite's own controls; and
repair 14.
