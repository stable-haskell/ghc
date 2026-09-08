<!-- SPDX-License-Identifier: Apache-2.0 -->
# Fable 5.1 verdict on the two findings — routed per the goal file

The goal file routes to Fable for *"goal completion, gate-relaxing decisions,
contradictory evidence, anything where being wrong is expensive."* Fable was
available; no HTTP 429, so no Opus substitution to declare.

Verdict summary: **HIGH 1 stands but for none of the reasons I gave. HIGH 2 is
MEDIUM.** Four of my claims are unsupported. All findings below re-verified by
me against source.

## HIGH 2 is regraded to MEDIUM

Under §1 prong 1 the artifact **verifies, builds identically, and dispatches
`7` to the first alt**. No well-formed source is miscompiled: `_LIT_INT`
(`lower.py:80`) admits only `-?\d+#`, so the text/value gap is exactly leading
zeros and `-0#` — neither of which GHC's printer emits. Under prong 2, no
plausible non-adversarial *change* introduces it; the gap already exists and is
reached only by deliberately typing `07#`.

It is a refusal-completeness defect of the "enumerated proxy" class, the same
tier as MEDIUM 3 in the same report. **Consequence for AC10: clause 2 (close
or declare with measurement), not clause 1.** The one-line fix should still
land.

This does not regrade H3, HIGH-A or HIGH-M: those concerned well-formed inputs
producing wrong output; this concerns an ill-formed input being accepted
rather than refused.

## HIGH 1 stands — on a basis I had not stated

**[verified]** Both justifications I gave are dead:

* **The "class the verifier rejects" branch is closed by the code.**
  `Emit.java:384` builds with `ClassFile.of()` and no options, so the JDK
  default `DeadCodeOption.PATCH_DEAD_CODE` applies — unreachable bytes become
  `nop…athrow` with a synthesised frame. And `Emit.java:152-156` runs
  `ClassFile.of().verify(bytes)` **before writing** and exits 2 on any error,
  so a verifier-rejected class cannot be the shipped artifact by construction.
* **The project's own executed suite already proves the dead-sequel shape
  verifies and runs.** `test_execute.py:414` `_swap_k` has a join body ending
  in an all-terminating `OpCase`, to which `lower.py:449-450` appends a dead
  `OpReturn(())`; that block is emitted, library-verified and executed by
  `test_self_jump_k_0_5_returns_5` (`:438`).

**The basis that holds** is §1's second prong plus §5's consistency principle.
The well-formed STG sequencing shape

    case (case s of {0# -> s; _ -> a}) of _ -> body      -- no binder

lowers with `OpReturn` appended to each inner alt (`lower.py:436-437`), so the
inner `OpCase` returns from the method and `body` is **dead**. With a binder
the same shape is refused (`_value_slot`, pinned by `test_lower.py:789`);
without one it is **silently miscompiled**. No instrument sees it:
`plan.py:_terminates` and `Emit.terminates` inspect only the last op, and the
library verifier passes patched dead code. That is the HIGH-M category —
emitted and ran wrong from a declared-input shape — which the freeze binds to
the same grade at `GOAL-0004-FREEZE.md:106-108`.

Evidence level: **static trace, not execution.** Accepted because the trace is
short and mechanical and `_swap_k` fixes the emitter's dead-code behaviour.

## Disposition confirmed, with one argument struck

Refusal is correct: dropping the dead sequel would **silently discard source**,
which is the defect with a different spelling.

**My "no frontend `Expr` adapter" argument is vacuous** and is withdrawn.
There is no non-test `Binding(` constructor anywhere in `backend/` or
`patches/` — every binding is hand-transcribed in tests. The restriction rests
on `_value_slot` and `test_lower.py:789`, not on an adapter.

The `:436-437` / `:449-450` inconsistency is **acceptable as a declared LOW**:
those dead returns follow an op that already returns correctly, and `_swap_k`
shows them harmless, whereas HIGH 1's dead ops are the user's continuation.
But it must be declared in `AC-STATUS.md` or a module docstring, not only in
the proposal.

**The third-twin risk is avoidable.** `plan.py` already imports from
`lowering.ir` and `lowering.lower`, so `lower.py` cannot import
`plan._terminates` (circular) — but moving the Python predicate into
`lowering/ir.py` and re-exporting from `plan.py` leaves **two**
implementations, not three, with `test_terminates_agree.py` binding them
unchanged.

## Clause 1: landing the repair does NOT start the count

It creates the delta a subsequent round would count. The legitimate sequence:

1. Operator approves the test change; **both patches land as code commits.**
2. **Round A** reviews every commit since `0a27f5d4` — the evidence commits
   plus the repair — and returns no HIGH. **Count = 1.**
3. **Round B** must review commits landed *since round A*. If only round A's
   own evidence commit exists, B reviews unchanged code and **does not count**.

Code landed merely to make a round countable is **expressly forbidden**
(`AC-STATUS.md:218-224`, `DECISIONS-PENDING.md:108-130`) — that is the R20
terminal case, and resolving it is an operator act. Genuinely motivated code
between A and B — closing M3, M4 or M6, or the `ir.py` twin consolidation —
would be legitimate.

Regrading HIGH 2 changes none of this: the finding round still returned HIGH 1.

## Four claims of mine that overstate — all corrected

1. **`PATH-TO-COMPLETION.md:43-48`** said "the shipped artifact exhibits them"
   and offered the verifier-reject branch. Both unsupported; stale against the
   proposal's own withdrawal.
2. **The cited review is unreachable from the repository.**
   `lowering-review-32d48784.md` lives in `.agent-runs/`, which
   **[verified]** `.gitignore:1` excludes. A later reader cannot re-derive the
   "independent review is complete" claim.
3. **"So `Emit`, `javac` and the JVM were exercised"** invites over-reading.
   **[verified]** `PlantTerminates.java:23-33` calls only `parseAll` and
   `terminates` by reflection — **the emission path was not exercised** by
   anything in this proposal. javac and the JVM ran; `Emit`'s emitter did not.
4. The `[verified]` markers on HIGH 1 in the original REPORT stay in the
   historical record, but **nothing should cite them as verified**.

Claims that hold: all six negative-control shapes accepted unpatched and
refused patched; the `Jump` binder fix needed and correct
(`_check_joins_local`, `lower.py:521-533`); 45 + 7 = 52; patch context lines
match HEAD; the reproduced-versus-static-trace scoping is now accurate.

## What Fable did not examine

Ran nothing. Did not verify the 45 existing `test_lower` tests pass under the
patch beyond spot-checking `:789`; did not read `plan.py` beyond
`_terminates`/`check_plan`; did not check corpus fixtures for the HIGH 1 shape;
did not locate the goal file's test-change rule beyond its quotation here.
