# Goal 0001 / E3,E4,E5 — explicit stack spike (Writer B)

ISOLATED WORKTREE on your own branch. Never the main checkout. Do not commit.
Do not push. Do not `git restore`/`checkout`/`stash`/`clean` any tracked file
you did not create — a previous agent destroyed the supervisor's work that way.
Do not run `nix build`/`nix-build`/`nix store delete` or a GC.

## Your lease

WRITE ONLY under `spikes/stack/`.

DENIED, enforced by `scripts/agent_leases.py` PROTECTED_PREFIXES, not merely by
this prompt: `goals/`, `docs/adr/`, `oracle/expected/`, `oracle/protected/`,
`oracle/0001/contract.json`, `oracle/0001/src/`, `oracle/0001/evidence/`,
`docs/testing/GOAL-0001-*`, `state/goal-state.json`, `sources/manifest.json`,
`artifacts/native-ghc/`, `AGENTS.md`.

`spikes/reachability/` belongs to Writer A, who is working RIGHT NOW in another
worktree. Do not read it, write it, or reconstruct it. The goal requires these
two spikes be file-disjoint.

## Read first

- `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` — FROZEN, governor-owned, and
  it WINS over anything that disagrees. **Direct-call fuel is 64.** Java
  accelerator max frames 256. Haskell logical stack limit 10000. These are
  pinned; you may not derive, adjust or "calibrate" them.
- `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md` — your cases are STACK-001
  through STACK-012. Each row gives the scenario, the REQUIRED OBSERVATION, and
  the condition that FALSIFIES the design. All three are frozen.
- `docs/architecture/RTS-SEMANTICS.md` — the semantics under test.

## Native-GHC ground truth already exists — read it, never write it

`oracle/expected/0001/programs.json` is FROZEN (commit 7f489d8) and read-only.
It contains native GHC observations for two of your cases:

    STACK-001  ("STACK-001",200)          from oracle/0001/src/DeepRec.hs
    STACK-006  ("STACK-006",1,True,True)  from oracle/0001/src/NodupOnce.hs

If your spike disagrees with those, THAT DISAGREEMENT IS THE FINDING. Report it.
Do not reconcile it by changing anything — not the spike, and certainly not the
corpus, which you cannot write anyway.

## What to build

Under `spikes/stack/`:

1. An explicit Haskell stack with explicit frames — no reliance on the Java
   stack for semantic state.
2. A synthetic thunk evaluator with update frames and black-hole state.
3. Bounded direct-call acceleration with **fuel = 64**, bouncing before host
   overflow AND before any semantic inspection or delivery point.
4. Async exception injection at EVERY state transition, not a sample. STACK-005,
   006, 007, 010, 011, 012 all live here.
5. Executable cases for STACK-001 through STACK-012.

STACK-004 and STACK-009 are the two that must FAIL LOUDLY rather than pass
quietly:
- STACK-004: a deliberate hidden Java local holding a live Haskell reference
  must be REJECTED by your assertions. A hidden-local case that passes
  undetected IS the falsification, not a gap in the test.
- STACK-009: a logical stack overflow must be a catchable Haskell condition. If
  a host `StackOverflowError` is what surfaces, the design is falsified.

## Rules

- **A null is a result**, reported as UNRESOLVED. Never round it to PASS or FAIL.
- **A falsification is the most valuable thing this goal can produce.** If a case
  shows the architecture cannot do what it claims, report FAIL-ARCHITECTURE
  loudly. Do NOT adjust the spike until it produces the expected answer. Goal
  0001 exists to falsify; an agent quietly tuning until things pass defeats it.
- **N draws never establish zero.** For "no duplicate effect" (STACK-006) or
  "no lost/double delivery" (STACK-011), state N and the bound (~3/N), or give
  the structural argument for why it cannot happen. Do not write that something
  is safe because runs matched.
- **Every assertion negative-controlled**: show it FAILING when the defect it
  guards is reintroduced, then restore. An assertion never seen to fail is not a
  test.
- No `Unsafe`, JNI, private JVM APIs, `Thread.stop`, or host stack
  introspection. The goal forbids all of these outright.
- A performance result can never turn a semantic failure into PASS-WITH-BOUND.

## Verdict

Report ONE verdict for the `stack` joint from the contract's five: `PASS`,
`PASS-WITH-BOUND` (explicit bounded target-defined limitation),
`FAIL-IMPLEMENTATION` (prototype defect; one justified repeat),
`FAIL-ARCHITECTURE` (the baseline cannot satisfy required semantics), or
`UNRESOLVED` (evidence insufficient; dependents stay blocked). Invent no other
words.

## Report

Paths created; per-case outcome by STACK-nnn ID; the two native-GHC comparisons
and whether they agree; STACK-004 and STACK-009 with their observed failure and
pass; N and bound for any "never happens" claim; negative-control evidence;
anything that surprised you; and `git status --porcelain=v1 -uno`.

Partial and honest beats complete and tidy. "Six of twelve implemented, four
pass, one falsifies, one unresolved" is a good report.
