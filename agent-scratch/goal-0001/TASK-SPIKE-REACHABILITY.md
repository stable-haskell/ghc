# Goal 0001 / E1 — reachability spike (Writer A)

ISOLATED WORKTREE on your own branch. Do not touch the main checkout. Do not
commit. Do not push. Do not `git restore`/`checkout`/`stash`/`clean` any tracked
file you did not create. Do not run `nix build`/`nix-build`/`nix store delete`
or a GC.

## Your lease

WRITE ONLY under `spikes/reachability/`.

DENIED, and these are enforced by `scripts/agent_leases.py` PROTECTED_PREFIXES,
not merely by this prompt: `goals/`, `docs/adr/`, `oracle/expected/`,
`oracle/protected/`, `oracle/0001/contract.json`, `oracle/0001/src/`,
`oracle/0001/evidence/`, `state/goal-state.json`, `sources/manifest.json`,
`artifacts/native-ghc/`, `AGENTS.md`. Also do not touch `spikes/stack/`,
`spikes/ffi/`, `spikes/classfile/` or `spikes/storage/` — those are other
writers' leases and the goal requires file-disjointness.

## Read first

- `oracle/0001/evidence/2026-09-04T120000Z-0001-activation-freeze-and-map/FREEZE-CRITERIA.md`
  — especially §0 (rules R1-R7) and E1. The criteria are FROZEN. You may not
  propose, adjust, or reinterpret a pass condition. If you believe a criterion is
  wrong, STOP and report; do not work around it.
- `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` — FROZEN and governor-owned.
  It sets the seeds, the thresholds and the verdict vocabulary. Where anything
  else disagrees with it, IT WINS. Reachability seed 20260820; HRP max
  fixed-point rounds 1024; HRP max chain length 64; HRP max objects 10000;
  random graphs 32.
- `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md` — the mandatory cases, with
  IDs. Yours are HRP-001 through HRP-010. Each row states the expected result
  AND the falsifying observation; both are frozen. Use these IDs; do not invent
  new ones.
- `docs/architecture/REACHABILITY-AND-GC.md` — the semantics being tested.
- `goals/0001-architecture-falsification-spikes.md` — non-goals and protected
  surfaces.

## What E1 asks

> Do cyclic key<->value and chained ephemeron cases reach the correct fixed
> point under the semantic-reachability pass, with administrative roots excluded?

PASS: every HRP case in the falsification matrix produces an executable
outcome matching an INDEPENDENT reference model, and admin roots are proven
excluded by a case that FAILS if they are counted.

FAIL: any case leaks, or clears a value that must survive.

INADMISSIBLE: a weak-reference-only implementation offered as proof of ephemeron
behaviour. The goal names this as a non-goal explicitly.

## What you build, and what you must NOT build

Build under `spikes/reachability/`:
1. A minimal controlled object graph over host-object storage.
2. A semantic tracer with administrative roots.
3. Executable cases for HRP-001 through HRP-010 from the falsification
   matrix, including the cyclic key<->value case (HRP-002) and the chained
   ephemeron case (HRP-003).
4. An admin-root exclusion case that FAILS if admin roots are counted as
   reachable. Demonstrate it failing before you make it pass; a case that has
   never been seen to fail is not evidence (R7).

Do NOT build the independent reference model. A separate agent writes it,
without seeing your code, because E1 requires the comparison be independent. If
you write both, the comparison only proves a bug agrees with itself, and the
review will treat it as a finding. Do not read, request, or reconstruct that
model.

## Rules that bind this experiment

- **R1 — a null is a result.** If a case does not behave as the architecture
  predicts, that is a FALSIFICATION and it is the single most valuable output
  this goal can produce. Report it loudly. Do NOT adjust the spike until it
  produces the expected answer. Goal 0001 exists to falsify.
- **R2 — no zero-rate claims.** For any "never happens" property, state N and
  the resulting bound (~3/N), or name the mechanism that makes it impossible by
  construction. Never write that something is deterministic because runs
  matched.
- **R3** — source presence is not evidence. Every claim needs a named test ID
  and an artifact hash.
- **R4** — a leak is a failed gate, never a pass.
- **R7** — every assertion is negative-controlled: show it FAILING when the
  defect is reintroduced, then restore.

## Verdict vocabulary — use the contract's, not your own

Report one verdict for the `reachability` joint, from the contract's five:
`PASS`, `PASS-WITH-BOUND` (an explicit bounded target-defined limitation),
`FAIL-IMPLEMENTATION` (prototype defect; one justified repeat),
`FAIL-ARCHITECTURE` (the baseline cannot satisfy the required semantics), or
`UNRESOLVED` (evidence insufficient; dependents stay blocked). Do not invent
other words, and note the contract's rule: a performance result cannot turn a
semantic failure into PASS-WITH-BOUND.

Four of your cases have native-GHC expected observations already frozen at
`oracle/expected/0001/programs.json` (HRP-001 `("HRP-001",1,True,True)`,
HRP-002 `("HRP-002",True)`, HRP-003 `("HRP-003",True,True)`). That file is
PROTECTED and frozen: read it, never write it. If your spike disagrees with it,
that disagreement is the finding — report it, do not reconcile it by editing
anything.

## Report

The paths you created; each mandatory case and its outcome; the admin-root
exclusion case with its observed failure and pass; N and the bound for any
stability claim; anything that surprised you or contradicted the architecture;
and `git status --porcelain=v1 -uno` in your worktree.

Report a partial result honestly rather than a complete-looking one. "Three of
seven mandatory cases implemented, two pass, one falsifies" is a good report.

---

## LEASE AMENDMENT (2026-09-04, after dispatch)

`spikes/reachability/reference/` is NOT yours. A separate agent is writing the
independent reference model there, concurrently, in its own worktree. Do not
create, read, or reconstruct that subtree.

Your lease is `spikes/reachability/` EXCLUDING `reference/`. Put the tracer and
the HRP cases anywhere else under your prefix.

This is not bookkeeping. E1's comparison is only meaningful if the model and the
tracer were authored without sight of each other; if you write both, or write
yours to match what you imagine theirs does, the comparison proves only that a
bug agrees with itself, and the review will treat it as a finding rather than as
evidence.
