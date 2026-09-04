# Goal 0001 reconciliation item 5 — interface/path/ownership map

You are in an ISOLATED WORKTREE. Do not touch the main checkout. Do not commit.
Do not push. Do not run `nix build`, `nix-build`, `nix store delete`, or a GC.
Do not `git restore`/`checkout`/`stash`/`clean` any tracked file you did not
yourself create — a previous run reverted the supervisor's concurrent work that
way.

## What this is

Goal 0001's pre-execution reconciliation gate, item 5, requires:

  "Fill in and commit an interface/path/ownership map for existing relevant
   code before broad changes."

This must exist BEFORE implementation, so that spikes cannot silently reach into
production modules and so that per-writer path leases can be enforced. You are
producing the map only. You are NOT implementing any spike.

Read first: `goals/0001-architecture-falsification-spikes.md` (especially
"Protected surfaces", "Multi-agent decomposition", "Non-goals") and `AGENTS.md`.

## Deliverable

Write `agent-scratch/goal-0001/INTERFACE-OWNERSHIP-MAP.md` containing:

1. **Existing tree survey.** What actually exists today under the paths Goal
   0001 touches or borders: `spikes/` (does it exist at all?), `oracle/`,
   `artifacts/`, `scripts/`, `tests/`, `nix/`, `docs/`. For each: purpose, who
   owns it, and whether Goal 0001 may write there. Report what IS, not what
   should be.

2. **Planned spike paths and their leases.** Goal 0001 names five spike areas:
   `spikes/reachability/`, `spikes/stack/`, `spikes/ffi/`, `spikes/classfile/`,
   `spikes/storage/`. For each give: the owning writer per the goal's
   decomposition (Writer A reachability, Writer B stack, Writer C FFM/classfile
   scheduled after one writer finishes), an explicit path allow-list, and an
   explicit deny-list. The goal requires file-disjoint worktrees for the
   reachability and stack spikes; make the disjointness checkable, not merely
   asserted.

3. **Protected surfaces, enumerated as concrete paths.** The goal protects:
   native-GHC oracle programs, expected observations, experiment thresholds,
   accepted ADRs, source/profile pins, protected oracle data. Turn each into
   real paths in this repo. Say exactly which files a delegated writer must
   never modify.

4. **Production-module boundary.** The goal states "Spikes may not introduce
   dependencies into production modules." Identify what counts as a production
   module in this repo today and state the rule in a form that could later be
   mechanically checked.

5. **Toolchain inventory for the spikes.** Goal 0001 needs a JDK (FFM,
   `java -Xverify:all`, classfile verification) and a native toolchain. Report
   what is actually available on this host and pinned in `flake.nix` / `nix/`.
   If a required toolchain is ABSENT or UNPINNED, say so plainly — that is a
   finding, and a blocker to name now rather than discover mid-spike.

6. **Gaps and blockers.** Anything Goal 0001 assumes that does not exist yet.

## Rules

- Report facts with paths and line numbers. Do not invent structure that is not
  there. If `spikes/` does not exist, say it does not exist.
- Where you state that something is absent, show the command that establishes
  absence.
- Do not create any spike scaffolding, directories, or placeholder code.
- Keep it a map, not a plan. The decision criteria are governor-owned and are
  being written separately; do not propose acceptance thresholds.

Report when done: the deliverable path, your key findings, and especially any
absent/unpinned toolchain.
