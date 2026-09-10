<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004: what remains, traced to its endpoint

Derived by working through `agent-scratch/jvm-ghc-full-implementation.goal`,
`oracle/0004/AC-STATUS.md` and `docs/testing/GOAL-0004-FREEZE.md` §1 and §5.
Every claim here is quoted or computed from those, not recalled.

> **Superseded in part, 2026-09-10. `AC-STATUS.md` is the authority on verdicts;
> this file is the route map.** Two corrections since it was written: the §1
> quotation below said *"a plausible non-adversarial change would produce one"*
> and the frozen text is *"introduces one that no instrument catches"* — a
> misquote inside a block quote presented as verbatim, now fixed. And *Clause
> 1: the counter is now at zero* was true when written and is not now: Rounds
> A and B (`b75026b2`, `1ff866e5`) each returned no HIGH. **AC10 is now
> PASS-WITH-BOUND** — the operator authorised Invalidating revision 1 to the
> freeze on 2026-09-10, closing R20; see *R20 — CLOSED* in `AC-STATUS.md`.
> **Ten of ten criteria are settled and the repository is still not complete**:
> the full gate is rc=2, the owed gate rerun is outstanding, and seven
> repository-wide HIGHs are open. This file's remaining route steps stand.

## Where the ten criteria actually stand

**Nine are settled.** AC3, AC6, AC7 PASS. AC1, AC2, AC4, AC5, AC8, AC9
PASS-WITH-BOUND, each with its bound stated in `AC-STATUS.md`. Rows 1, 3 and 9
carry narrowings added 2026-09-09 and written onto the rows themselves
2026-09-10.

**AC10 is PASS-WITH-BOUND** as of 2026-09-10, so **all ten are settled**. Two
of the three things that blocked the completion ritual are now cleared:
`make ready` is rc=0 in the MAIN tree and the `AGENTS.md:31` gate rerun is
discharged by it (`oracle/0004/evidence/2026-09-10-check-report/`). **That is
one draw, not a fix** — `make ready` contains the intermittent mode-1 failure,
and a green run is the majority outcome at its rate.

What remains outside this goal: seven repository-wide HIGHs, open and owned by
no active goal, which block **Goal 0005's** reconciliation gate rather than
AC10. `goals/0021-stranded-defect-repair.md` is proposed to own them and awaits
operator activation.

## AC10's condition, exactly as frozen

The freeze defines the terms in advance (§1), because leaving them undefined
"cost Goal 0003 eleven review rounds, three invalidating revisions and an
eventual PARTIAL":

> **HIGH** — the shipped artifact exhibits the defect: a class the verifier
> rejects, a build that is not byte-identical, a symbol that resolves
> differently, a loader that leaks. **Or** a plausible non-adversarial change
> introduces one that no instrument catches.

§5 gives two clauses, and **both** must hold:

> 1. **Two consecutive rounds return no HIGH finding in the code**, each round
>    reviewing every commit landed since the previous one — including the
>    repairs made in response to it. A round that reviews only unchanged code
>    does not count toward the two.
> 2. **Every MEDIUM is either closed or declared** … with the measurement
>    behind it.

> When both hold, AC10 is PASS-WITH-BOUND and the bound is the union of the
> two rounds' stated coverage — not a claim of absence.

## Clause 1: the counter is now at zero, not at one

The review I ran for the 50-commit gate **is** a round of the kind clause 1
requires — it covered production code changed across 108 commits — and it
**returned two HIGH findings in the code** (`evidence/2026-09-08-review-gate-1138/`).

**Fable regraded them.** See
`evidence/2026-09-08-review-gate-1138/FABLE-VERDICT.md`.

* **HIGH 1 stands**, but not on the reasoning this document previously gave.
  The verifier-rejection branch is **closed by construction** — `Emit` builds
  with `ClassFile.of()` and no options, so the JDK default patches dead code,
  and it verifies before writing and exits 2 on error. The project's own
  executed suite already shows the dead-sequel shape verifying and running
  (`test_execute.py` `_swap_k` / `test_self_jump_k_0_5_returns_5`). What holds
  instead: a well-formed sequencing shape **without** a binder is silently
  miscompiled, while the same shape **with** one is refused — HIGH-M, on a
  static trace.
* **HIGH 2 is MEDIUM.** The artifact verifies, builds identically and
  dispatches correctly; no well-formed source is miscompiled, since the
  text/value gap is exactly leading zeros and `-0#`, which GHC's printer does
  not emit. It moves to **clause 2**, not clause 1.

So clause 1 needs **two more rounds after the repairs**, not one. The
consecutive count is zero.

## The remaining work, in order

1. **Repair the two HIGHs** in `backend/lowering/lower.py`. Finding 2 is one
   line — compare over `_int_hash_as_java_long(tag)`, which the next line
   already computes. Finding 1 needs a *terminates* predicate over the
   returned op tuple in `_lower_expr`, checked before a sequel is appended;
   an emptiness test on `dests` cannot express it. Each needs a negative
   control per the goal file: prove the new assertion fails when the defect is
   reintroduced, then restore.
2. **Consider the four MEDIUMs** from the same review — the one-path-only
   `_check_case_tag`, `check_plan` outside the recursion window, the tautological
   `check_slots_not_arity`, and the `Loader.identityOf` twin gap. Clause 2
   requires each closed **or declared with its measurement**.
3. **Round N+1**, covering the repairs. Must return no HIGH.
4. **Round N+2**, covering N+1's repairs. Must return no HIGH. Clause 1 is
   then satisfied and the bound is the union of the two rounds' coverage.
5. **Clause 2's two open items** — both operator decisions, both blocked:
   * **MEDIUM-R** (decision 1) — closed by applying the withheld patch, or
     declared with its measurement. The patch changes two production
     assertions and needs explicit approval.
   * **R06** (decision 2) — declared; consequence unmeasured. Measuring it is
     sequence A, which **fits** the proposed budget (1710s against 2220s
     admissible).

     **Correction.** Fitting the budget does **not** replenish the exhausted
     infrastructure retry count in `RESOURCE-BUDGETS.md`. An additional
     attempt still requires the committed budget disposition that document
     demands, made BEFORE the run. Sequence A fitting removes one obstacle
     (the plan is admissible); it does not remove the other (the retry
     allowance is spent). Both are needed.
6. **Then AC10 is PASS-WITH-BOUND** and all ten criteria are settled.
7. **Then the per-goal completion ritual**, verbatim from the goal file:
   fresh read-only adversarial review → gates green in the MAIN tree with real
   exit codes → evidence package citing the real commit hash → completion
   record binding artifact hashes → mark 0004 complete and 0005 ready →
   annotated tag if the review gate is due → 0005's pre-execution gate.

## What is NOT on this path

**The seven repository-wide HIGHs do not block AC10.** AC10's scope is *"no
unresolved critical/high verifier, classloader, determinism, or ABI finding"*
in **this goal's artifact**. R05 and R15 belong to Goal 0001, which is
complete and which the goal file forbids re-opening; R01-R04 and R08 are
infrastructure and scripts, outside `backend/**`. None is workable under the
active goal, and none is in AC10's four categories. They remain open as
declared debt — decision 5 asks where they should live.

This matters: if they were AC10 blockers, Goal 0004 could never complete,
because no active goal may touch them.

**The owed gate rerun** (after the metadata-only history correction) is an
`AGENTS.md` obligation, not an AC10 clause. Still outstanding.

## Scope: AC10 is not repository completion

AC10 is narrow — *"no unresolved critical/high verifier, classloader,
determinism, or ABI finding"* in this goal's artifact. Satisfying it settles
**Goal 0004's tenth criterion**. It does not mean the repository is complete,
the gates are green, or the open HIGH findings elsewhere are resolved.

Distinct and still outstanding regardless of AC10: the seven repository-wide
HIGHs; the gate rerun owed after the metadata correction; a full green gate in
the MAIN tree, which the completion ritual requires separately; and the review
tag withheld at 108 commits. **Do not read a runtime goal badge, or an AC10
verdict, as repository completion.**

## The critical-path summary

Two code repairs, then two clean review rounds, then two operator decisions —
one of which (R06) needs only sequence A, which fits the existing budget.

Everything else in this goal is settled.
