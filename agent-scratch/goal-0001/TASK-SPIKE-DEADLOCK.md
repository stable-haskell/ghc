# Goal 0001 / E2 — blocked-indefinitely spike (Writer A, second joint)

ISOLATED WORKTREE, your own branch. Never the main checkout. Do not commit, do
not push. Do not `git restore`/`checkout`/`stash`/`clean` any tracked file you
did not create. No `nix build`/`nix-build`/`nix store delete`/GC.

## Lease

WRITE ONLY under `spikes/deadlock/`.

`spikes/reachability/` is DONE and committed — you may READ it and reuse its
heap/tracer types, but do not modify it. `spikes/reachability/reference/` and
`spikes/stack/` belong to other authors; do not touch either. Protected and
denied by `scripts/agent_leases.py`: `goals/`, `docs/adr/`, `oracle/expected/`,
`oracle/protected/`, `oracle/0001/*`, `docs/testing/GOAL-0001-*`,
`state/goal-state.json`, `sources/manifest.json`, `artifacts/native-ghc/`,
`AGENTS.md`.

## Read first

- `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md`, section "Blocked-indefinitely
  reachability" — your cases are DEAD-001 through DEAD-008. Each row gives the
  scenario, the required observation, and what FALSIFIES the design. All frozen.
- `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` — FROZEN, governor-owned, wins
  over anything that disagrees.
- `docs/architecture/REACHABILITY-AND-GC.md` §5, the wait-resource half:
  `for resource in allWaitResources: if resource is independently marked: ...`
- `oracle/0001/evidence/2026-09-04T220000Z-0001-e1-reachability-joint-verdict/`
  — read this before you start. It explains why the reachability joint came back
  UNRESOLVED and what it cost.

## What E2 asks

> Are blocked-fiber self-retention and two-resource mutual cycles classified
> correctly WITHOUT destroying continuations still needed for exception delivery?

PASS requires BOTH halves. Correct classification achieved by destroying the
continuation is a FAIL, not a partial pass — the second half is the hard part
and the whole reason this joint exists.

DEAD-001's falsifier is precisely "continuation's Java reference prevents
detection", and DEAD-008's is "native roots are not enumerable". Those are the
two most likely genuine falsifications in this joint. If either happens, report
`FAIL-ARCHITECTURE` loudly and stop; do not engineer around it.

## Build under `spikes/deadlock/`

Executable cases for DEAD-001..DEAD-008, plus for each a POSITIVE test that the
continuation survives classification and can still receive its exception.

## The independence requirement applies again, and it is why E1 is UNRESOLVED

The E1 reference model deliberately declined the wait-resource half of §5,
raising `OutOfScopeError` rather than guessing. So you have NO independent model
for DEAD-*. That means:

- **Do not grade a case the specification does not determine.** In E1 the tracer
  chose a resurrection profile for HRP-006 and reported PASS; the independent
  model refused to grade it; the joint is UNRESOLVED as a result. Do not repeat
  that. If a row's "required observation" names no observation, or no frozen
  document selects the profile it depends on, report that case **UNRESOLVED**
  and say exactly which document is silent.
- Flag ambiguities as findings. A specification gap you surface is worth more
  than a case you grade against your own assumption.

## Rules

- A null is a result: report UNRESOLVED, never rounded to PASS or FAIL.
- For "no lost/double wake" (DEAD-006) and "exactly one valid exception path"
  (DEAD-007), N runs BOUND a rate at ~3/N and NEVER establish zero. State N and
  the bound, or give the structural argument. Do not write that something is
  safe because runs matched.
- Every assertion negative-controlled: show it FAILING when the defect is
  reintroduced, then restore. An assertion never observed failing is not a test.
- No `Unsafe`, JNI, private JVM APIs, `Thread.stop`, or host stack
  introspection.
- A performance result can never turn a semantic failure into PASS-WITH-BOUND.

## Verdict

ONE verdict for the `deadlock` joint from the contract's five: PASS,
PASS-WITH-BOUND, FAIL-IMPLEMENTATION, FAIL-ARCHITECTURE, UNRESOLVED. No other
words.

## Report

Paths; per-case outcome by DEAD-nnn; for each case whether the spec DETERMINED
it or you had to flag an ambiguity (name the silent document); the
continuation-survival evidence for DEAD-001 and DEAD-002; N and bound for every
"never happens" claim; negative-control evidence; and
`git status --porcelain=v1 -uno`.

Partial and honest beats complete and tidy.
