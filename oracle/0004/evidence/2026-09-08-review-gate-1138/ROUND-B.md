<!-- SPDX-License-Identifier: Apache-2.0 -->
# Round B — §5 clause 1. Verdict: **no HIGH.**

# **Clause 1 is SATISFIED, 2 of 2.**

Reviewer: Fable 5.1. Pin `8b591a81`. Scope: the one commit since Round A
(`b75026b2`), with a real code delta across `ir.py`, `lower.py`, `plan.py` and
`test_lower.py`. Nothing executed; static reasoning throughout.

## The attack that mattered: the change alters emitted bytecode

This was the only change in the whole sequence that alters *output* rather
than refusals. Fable traced it to a conclusion rather than trusting the green
suite:

The only inputs where `terminates` is true but the old last-op `isinstance`
was false are bodies ending in a **terminating `OpCase`** — and on every such
path `dests` is `()`. So the removed op was **always exactly `OpReturn(())`**,
emitting `clearResults; return` after code that already returned or jumped on
every path. Unreachable, both before and after.

Consumers checked individually: `emit.py`'s `_enc_ops` and `_max_slot` (no
last-op assumption; the removed op contributed no slot, so the `slots` header
is unchanged); `Emit.java`'s `emitCase` (outer `terminates` true for both the
old `[CASE, RETURN]` and new `[CASE]` shapes, so no `goto after` either way);
`emitMethod` (a method may now end on a `goto`/`return` inside the last alt,
which is legal); the parser (already accepts an alt body of exactly `[CASE]`,
exercised by existing fixtures); and `plan.py`'s join, final-shard, peel and
cont rules. Estimates only **decrease**, and any shifted boundary is still
validated by `check_plan`.

`_swap_k` was traced to its new lowering explicitly — body `(OpJump k (0,1),)`,
join `k` body a single `OpCase` — and the Java it produces ends on a `goto`
with no `after` label. Previously the same, plus the dead pair.

## The other five

* **`_lower_body`**: no behavioural change. `_lower_case` refuses empty alts
  and appends a return to every non-terminating alt, so every lowerer-produced
  `OpCase` satisfies `terminates`; the new predicate equals the old test on
  every reachable input, and is correct on the unreachable one.
* **Consolidation**: `test_terminates_agree` calls `_terminates` on 18 shapes,
  and since it *is* `ir.terminates` the call reaches the one implementation.
  `PlantTerminates` reflects onto the private `Emit.terminates`. **Not a test
  of an alias.**
* **Diagnostic**: the new guards fire only when the last op is
  `OpReturn`/`OpJump`. The pinned test's scrutinee lowers to an `OpCase`-last
  sequence and still reaches `_value_slot`. Four call sites traced.
* **The three tests**: each verified to fail with its own fix reverted.
* **`plan.py`**: all six call sites resolve to the alias; `ir.py` imports
  nothing from `lower`/`plan`, so no cycle.

## LOW findings, and why they are DECLARED rather than fixed

**No MEDIUM in code.** Five LOW:

1. **Record** — `AC-STATUS.md` still declares the third-implementation MEDIUM
   as open. **Closed by this commit**; recorded below.
2. **Record** — stale `_ops_terminate` names in `test_lower.py:975,:994`; the
   comment at `lower.py:409-412` ("`_value_slot` runs first") is now
   contradicted by `:418`; `test_terminates_agree.py:3,:174` and
   `Emit.java:636` still name `plan.py:_terminates` rather than
   `ir.terminates`.
3. **Coverage** — **the join-site fix (`lower.py:490`) has no negative
   control.** Reverting it alone leaves every test green.
4. **Coverage** — the identity test binds names, not the absence of a copy
   under another name.
5. `plan.py:43`'s `# noqa: F401` is unneeded.

**Why they are not being fixed now.** Items 2-5 require touching code. Clause
1 is satisfied by rounds A and B *covering every commit through `8b591a81`*.
Landing further code would leave commits outside that coverage and require
re-establishing clause 1 — two more review rounds for a set of LOWs.

Clause 2 explicitly permits "closed **or declared** with the measurement", so
they are declared here, with their measurements, which is the proportionate
disposition. **This is a judgement about proportion, not a claim they are
harmless** — item 3 in particular leaves the join fix unprotected against
regression, and an operator who wants that control added should say so,
accepting the cost of re-establishing clause 1.
